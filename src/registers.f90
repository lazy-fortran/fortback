! Registers for values. Each value is alive in pieces of blocks. Values that phis join get one place if they are never alive
! together. The ones that are used most often for the time they need a register choose first, those without one stand in memory.
!
! processor.f90 names the registers and those that a call keeps.
module registers
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: o_smaller, o_larger, o_leading_zeros, &
                o_remainder, o_square_root, type_is_real, type_bytes, t_none, t_i32, t_i64, t_u32, t_u64, &
                o_convert, o_constant, o_local, o_parameter, &
                o_load, o_store, o_add, o_subtract, o_multiply, o_divide, o_and, o_or, o_xor, o_fence, o_call, o_call_address, &
                o_copy_memory, o_clear_memory, o_equal, o_not_equal, o_greater_equal, o_address, o_procedure_address
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, index_of, scale_of, n_of, a_of, block_of, next_of, &
                    operand, final_value, make_value, link_first, link_last, link_before, operand_from, block_count, first_of, &
                    end_kind, &
                    end_value, to_1, order, order_count, grow, grow_long, lanes_of, wide_used, has_list, is_constant, is_short, &
                    is_commutative, returns_twice, c_phi, c_bits, c_select, c_rare, c_quiet, c_fused, c_numbers, c_splat, &
                    c_wide_call, c_add_subtract, c_pair, c_lane, c_reduce, c_given, e_branch, e_return, replace
  use operands, only: list_operands, listed, listed_count, places_in, operand_at, put_operand, count_uses
  use edges, only: sequence, reached_count, before_first, before_count, before, loop_depth, loop_head, loop_before, successors, &
                   successor
  use processor, only: registers_count, holds_reals, most_candidates, whole_register, real_register, is_kept, is_changed_by_copy, &
                       is_spare, is_arm64, argument_register, register_arguments
  implicit none
  private
  public :: choose_addresses, assign_registers, split_at_loops, register_of, slot_of, slots, given_slot, &
            stays_given, has_wide_slots, is_folded, needs_place, is_made_again, is_wide_number
  public :: is_used, enter_block, leave_block, list_stays, stay_now, stay_register, &
            loads_at, stores_at

  integer, allocatable :: uses(:)                    ! number of uses of each value
  integer, allocatable :: questions(:)               ! how many branches and choices of its block need the comparison
  integer, parameter :: most_questions = 3
  logical, allocatable :: folded(:)                  ! a comparison that only the end of its block uses
  integer, allocatable :: place(:)                   ! of the operation in the program
  integer, allocatable :: block_begin(:), block_stop(:)
  integer, allocatable :: use_first(:), use_place(:), use_block(:)
  integer, allocatable :: used(:)                    ! operands of one operation
  integer :: used_count

  integer :: parts                                   ! a time in which a value is alive, within one block
  integer, allocatable :: part_from(:), part_to(:), part_block(:), part_next(:), part_of(:)
  integer, allocatable :: part_first(:), part_last(:)          ! for each value, then for its web
  integer, allocatable :: part_in(:), stamp(:)       ! for each block: the part of the present value

  integer, allocatable :: web(:)                     ! a value that stands for all with the same place
  integer, allocatable :: near(:)                    ! another web whose register would save a copy
  integer, allocatable :: wanted(:)                  ! the register from which the value comes or to which it goes, -1: none
  integer, allocatable :: heir(:)                    ! an operation that can work in the register of this first operand
  integer(int64), allocatable :: frequency(:), weight(:)
  integer(int64), allocatable :: cost(:)             ! of standing in memory: how often the web is used
  integer, allocatable :: homeless(:), in_the_way(:) ! webs without a register, webs that have to leave theirs
  logical, allocatable :: meets_call(:), meets_copy(:), meets_spare(:)
  integer, allocatable :: web_register(:), web_slot(:)
  integer, allocatable :: ranked(:)
  integer :: webs

  integer, allocatable :: taken_first(:)             ! for each register and block: parts there
  integer, allocatable :: taken_next(:)
  integer(int64), allocatable :: busy(:)             ! one bit for each register, or kind of event, and place in the program
  integer, parameter :: e_call = registers_count, e_copy = registers_count + 1       ! a copy changes rsi and rdi
  integer, parameter :: e_spare = registers_count + 2          ! changes rdx
  integer :: busy_words                              ! of 64 bits for each register
  integer, parameter :: most_in_the_way = 200
  integer :: slots
  integer, parameter :: given_slot = 1000000         ! above it: the distance of a parameter from the frame, which is its own slot
  logical :: has_wide_slots                          ! four slots each, that begin at a multiple of 32 bytes if the frame does
  integer :: marks
  integer, allocatable :: waiting(:), free_at(:), first_place(:), last_place(:), list(:)
  logical :: is_taken(registers_count)               ! by any value of the procedure, for register r at r + 1

  integer :: calls, quiet_loops
  integer, allocatable :: calls_at(:), calls_until(:)          ! calls in front of each value, and in front of its last use
  integer, allocatable :: shared(:)                  ! 1: this web has its register together with a copy
  integer, allocatable :: early(:)                   ! uses of each value with no call since its definition
  integer, allocatable :: meets(:)                   ! 1: this value, or one that phis join with it, is needed behind a call
  integer, allocatable :: block_calls(:), loop_calls(:), loop_first_calls(:)  ! first: in front of it
  integer, allocatable :: quiet_loop(:), loud(:)
  integer, allocatable :: loop_front(:), loop_exit(:)          ! for the first block of a loop: the one block in front, or behind
  integer, allocatable :: copies(:)                  ! of each value for the loops, one after the other
  integer :: values_before
  integer, parameter :: most_stays = 400, deepest_nest = 30
  integer :: stays                                   ! webs in memory with a register for a loop
  integer, parameter :: least_uses = 3      ! in a block that loads a web for itself
  integer, allocatable :: stay_first(:), stay_next(:)          ! of each loop, by its first block
  integer, allocatable :: stay_in(:)                 ! of each block for itself
  integer, allocatable :: stay_web(:), stay_register(:), stay_changes(:), stay_comes_in(:)
  integer, allocatable :: stay_now(:), tried(:)
  integer, allocatable :: needed_by(:)               ! of a loop: the last web that it sets or uses
  integer, allocatable :: stay_host(:), stay_loop(:) ! the web that gives its register away for the loop, 0: the register was free
  integer, allocatable :: distances(:)               ! different ones next to each other in the accesses to an address
  integer(int64), allocatable :: last_distance(:)

contains

  function bits_within(before_it, behind_it, from, to) result(bits)
    integer, intent(in) :: before_it, behind_it, from, to
    integer(int64) :: bits
    bits = -1
    if (before_it == 0) bits = ishft(bits, iand(from, 63))
    if (behind_it == 0) bits = iand(bits, ishft(-1_int64, iand(to, 63) - 63))
  end function bits_within

  function is_left(p, b) result(answer)              ! the innermost loop around p, on the way to b
    integer, intent(in) :: p, b
    logical :: answer
    integer :: k
    answer = .false.
    if (loop_head(p) == 0) return
    k = loop_head(b)
    do while (k > 0)
      if (k == loop_head(p)) return
      k = loop_before(k)
    end do
    answer = .true.
  end function is_left

  function share_of(p, b) result(f)
    integer, intent(in) :: p, b
    integer(int64) :: f
    integer :: k, inside, outside
    inside = 0
    outside = 0
    do k = 1, successors(p)
      if (is_left(p, successor(p, k))) outside = outside + 1
      if (.not. is_left(p, successor(p, k))) inside = inside + 1
    end do
    f = frequency(p)
    if (is_left(p, b)) then
      if (inside > 0) f = f/8
      f = f/outside
    else
      if (outside > 0) f = f - f/8
      f = f/inside
    end if
  end function share_of

  ! How often each block runs, as far as its place tells: a loop eight times, each way of a branch equally often
  subroutine find_frequencies()
    integer :: i, k, b, p
    integer(int64) :: f
    call grow_long(frequency, block_count + 1)
    do i = 1, block_count
      frequency(i) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      f = 0
      do k = before_first(b), before_first(b) + before_count(b) - 1
        p = before(k)
        f = f + share_of(p, b)                       ! 0 for the way back from the end of a loop
      end do
      if (i == 1) f = 4096
      if (loop_head(b) == b) f = 8*f
      frequency(b) = min(max(f, 1_int64), 1099511627776_int64)
    end do
  end subroutine find_frequencies

  function length_of(w) result(length)
    integer, intent(in) :: w
    integer(int64) :: length
    integer :: p
    length = 1
    p = part_first(w)
    do while (p > 0)
      length = length + part_to(p) - part_from(p)
      p = part_next(p)
    end do
  end function length_of

  ! ------ Before the registers: which operation takes over which other one

  subroutine widen_loads()                           ! a number that is only needed with 64 bits is loaded so
    integer :: i, v, x, next, from
    call count_uses(uses)
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        next = next_of(v)
        if (code_of(v) == c_bits .and. lanes_of(v) == 0) then    ! the load can take them for the other kind of register
          x = x_of(v)
          if (code_of(x) == o_load .and. lanes_of(x) == 0) then
            if (uses(x) == 1 .and. a_of(x) == 0) then
              type_of(x) = type_of(v)
              uses(x) = uses(v)
              call replace(v, x)
            end if
          end if
        else if (code_of(v) == o_convert) then
          x = final_value(x_of(v))
          from = a_of(v)
          if (code_of(x) == o_load .and. lanes_of(x) == 0 .and. (type_of(v) == t_i64 .or. type_of(v) == t_u64) .and. &
              (from == t_i32 .or. from == t_u32)) then
            if (uses(x) == 1 .and. a_of(x) == 0 .and. type_bytes(type_of(x)) == 4) then
              a_of(x) = from
              type_of(x) = type_of(v)
              call replace(v, x)
            end if
          end if
        end if
        v = next
      end do
    end do
  end subroutine widen_loads

  subroutine choose_addresses()                      ! base + index*scale in one load or store
    integer :: i, v, x, base, other
    logical :: is_open
    call widen_loads()
    if (is_arm64) call count_distances()
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        if ((code_of(v) == o_load .or. code_of(v) == o_store) .and. index_of(v) == 0) then
          x = x_of(v)
          is_open = code_of(x) == o_add
          if (is_open .and. is_arm64) is_open = distances(x) < 3
          if (is_open) then
            base = x_of(x)
            other = y_of(x)
            if (is_scaled(base) .and. .not. is_scaled(other) .or. is_frame(other)) then
              base = other
              other = x_of(x)
            end if
            if (.not. is_constant(other) .and. .not. is_constant(base) .and. .not. is_frame(other)) then
              x_of(v) = base
              index_of(v) = other
              if (is_scaled(other)) then
                index_of(v) = x_of(other)
                scale_of(v) = int(n_of(y_of(other)))
              end if
            end if
          end if
        end if
        v = next_of(v)
      end do
    end do
  end subroutine choose_addresses

  ! An access of ARM64 has either an index or a distance, so a sum with several distances is better made once
  subroutine count_distances()
    integer :: i, v, x
    call grow(distances, values_count + 1)
    call grow_long(last_distance, values_count + 1)
    do i = 1, values_count
      distances(i) = 0
    end do
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        if (code_of(v) == o_load .or. code_of(v) == o_store) then
          x = x_of(v)
          if (distances(x) == 0 .or. last_distance(x) /= n_of(v)) distances(x) = distances(x) + 1
          last_distance(x) = n_of(v)
        end if
        v = next_of(v)
      end do
    end do
  end subroutine count_distances

  function is_call(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = code_of(v) == o_call .or. code_of(v) == o_call_address .or. code_of(v) == c_wide_call
  end function is_call

  function is_frame(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = code_of(v) == o_local .or. code_of(v) == o_parameter
  end function is_frame

  function is_scaled(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (code_of(v) /= o_multiply .or. type_is_real(type_of(v))) return
    if (.not. is_constant(y_of(v)) .or. is_constant(x_of(v))) return
    answer = n_of(y_of(v)) == 2 .or. n_of(y_of(v)) == 4 .or. n_of(y_of(v)) == 8
  end function is_scaled

  function is_folded(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = folded(v)
  end function is_folded

  function is_made_again(v) result(answer)           ! at each use: that is as fast as a copy
    integer, intent(in) :: v
    logical :: answer
    answer = is_frame(v)
    if (code_of(v) == o_constant) then               ! a real one stands in memory behind the procedure
      answer = type_is_real(type_of(v)) .and. a_of(v) == 0             ! 1: in front of a loop of ARM64, a register serves all uses
      if (.not. type_is_real(type_of(v))) answer = is_short(n_of(v))
    end if
  end function is_made_again

  function is_wide_number(v) result(answer)          ! a constant in all lanes. Without a register it is read from behind the procedure
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (is_arm64 .or. code_of(v) /= c_splat) return
    answer = code_of(x_of(v)) == o_constant
  end function is_wide_number

  function needs_place(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (type_of(v) == t_none .or. code_of(v) == o_store .or. code_of(v) == c_quiet) return
    if (folded(v)) return
    answer = .not. is_made_again(v)
  end function needs_place

  function is_used(r) result(answer)                 ! register r by any value of the procedure
    integer, intent(in) :: r
    logical :: answer
    answer = is_taken(r + 1)
  end function is_used

  function register_of(v) result(r)                  ! -1: none
    integer, intent(in) :: v
    integer :: r
    r = web_register(web_of(v))
  end function register_of

  function slot_of(v) result(s)                      ! 1, 2, ... in memory
    integer, intent(in) :: v
    integer :: s
    s = web_slot(web_of(v))
  end function slot_of

  function web_of(v) result(w)
    integer, intent(in) :: v
    integer :: w
    w = v
    do while (web(w) /= w)
      w = web(w)
    end do
  end function web_of

  ! ------ Uses

  subroutine add_used(v)
    integer, intent(in) :: v
    if (v == 0) return
    if (is_made_again(v)) return
    used_count = used_count + 1
    call grow(used, used_count)
    used(used_count) = v
  end subroutine add_used

  subroutine add_operand(v)                          ! of a load within the operation: its address
    integer, intent(in) :: v
    if (v == 0) return
    if (code_of(v) == o_load) then
      if (folded(v)) then
        call add_used((x_of(v)))
        call add_used((index_of(v)))
        return
      end if
    end if
    if (code_of(v) == c_pair .and. folded(v)) return
    call add_used(v)
  end subroutine add_operand

  subroutine list_used(v)                            ! by the operation v, which is no phi
    integer, intent(in) :: v
    integer :: k
    used_count = 0
    if (folded(v)) return
    if (has_list(code_of(v))) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        call add_used((operand(k)))
      end do
    else
      call add_operand((x_of(v)))
      call add_operand((y_of(v)))
    end if
    if (z_of(v) > 0) then
      if (code_of(z_of(v)) == o_load .or. code_of(z_of(v)) == c_pair) then
        call add_operand((z_of(v)))
      else if (folded(z_of(v))) then                 ! a comparison for c_select
        call add_used((x_of(z_of(v))))
        call add_used((y_of(z_of(v))))
      else
        call add_used((z_of(v)))
      end if
    end if
    call add_used((index_of(v)))
  end subroutine list_used

  subroutine list_used_at_end(b)
    integer, intent(in) :: b
    integer :: v
    used_count = 0
    v = end_value(b)
    if (v == 0) return
    if (folded(v)) then
      call add_used((x_of(v)))
      call add_used((y_of(v)))
    else
      call add_used(v)
    end if
  end subroutine list_used_at_end

  subroutine fold_comparisons()
    integer :: i, b, v, k
    do i = 1, values_count
      uses(i) = 0
      questions(i) = 0
      folded(i) = .false.
    end do
    do i = 1, order_count
      b = order(i)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == c_phi) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            uses(operand(k)) = uses(operand(k)) + 1
          end do
        else
          call list_used(v)
          do k = 1, used_count
            uses(used(k)) = uses(used(k)) + 1
          end do
        end if
        v = next_of(v)
      end do
      if (end_value(b) > 0) uses(end_value(b)) = uses(end_value(b)) + 1
    end do
    do i = 1, order_count
      b = order(i)
      v = end_value(b)
      if (end_kind(b) == e_branch) call note_question(v, b)
      v = first_of(b)
      do while (v > 0)
        if ((code_of(v) == c_select .or. code_of(v) == c_rare) .and. lanes_of(v) == 0) call note_question((z_of(v)), b)
        v = next_of(v)
      end do
    end do
    do i = 1, order_count
      v = end_value(order(i))
      if (v > 0 .and. end_kind(order(i)) == e_branch) folded(v) = questions(v) > 0 .and. questions(v) == uses(v)
      v = first_of(order(i))
      do while (v > 0)
        if ((code_of(v) == c_select .or. code_of(v) == c_rare) .and. lanes_of(v) == 0) call fold_condition(z_of(v))
        v = next_of(v)
      end do
    end do
  end subroutine fold_comparisons

  ! A comparison is made where its answer is needed, also for several choices: once more costs less than the answer as a number
  subroutine note_question(v, b)
    integer, intent(in) :: v, b
    if (code_of(v) < o_equal .or. code_of(v) > o_greater_equal .or. block_of(v) /= b) return
    questions(v) = questions(v) + 1
  end subroutine note_question

  subroutine fold_condition(v)                       ! of a choice. Real numbers that are equal need two tests
    integer, intent(in) :: v
    folded(v) = questions(v) > 0 .and. questions(v) == uses(v) .and. questions(v) <= most_questions
    if (type_is_real(a_of(v)) .and. (code_of(v) == o_equal .or. code_of(v) == o_not_equal)) folded(v) = .false.
  end subroutine fold_condition

  ! A load whose number only one operation needs is done by this operation, if nothing between them can change the memory. That is
  ! its second operand, or one of the three of c_fused
  subroutine fold_loads()
    integer :: i, b, v, code, last_change
    do i = 1, order_count
      b = order(i)
      last_change = -1
      v = first_of(b)
      do while (v > 0)
        code = code_of(v)
        if (code == c_fused) then
          if (can_fold((y_of(v)), v, last_change)) then
            folded(y_of(v)) = .true.
          else if (can_fold((x_of(v)), v, last_change)) then
            call exchange_operands(v)
            folded(y_of(v)) = .true.
          else if (can_fold((z_of(v)), v, last_change)) then
            folded(z_of(v)) = .true.
          end if
        else if (code == c_splat .and. .not. is_arm64) then
          if (can_fold_number((x_of(v)), v, last_change)) folded(x_of(v)) = .true.
        else if (code == c_pair .and. n_of(v) == 0 .and. .not. is_arm64) then
          if (can_fold_half((y_of(v)), v, last_change)) folded(y_of(v)) = .true.
        else if (reads_memory(v)) then
          if (can_fold((y_of(v)), v, last_change)) then
            folded(y_of(v)) = .true.
          else if (is_commutative(code) .and. .not. is_constant(y_of(v))) then
            if (can_fold((x_of(v)), v, last_change)) then
              call exchange_operands(v)
              folded(y_of(v)) = .true.
            end if
          end if
        end if
        if (code == o_store .or. code == o_call .or. code == o_call_address .or. code == o_copy_memory .or. &
            code == o_clear_memory .or. code == o_fence) last_change = place(v)
        v = next_of(v)
      end do
    end do
  end subroutine fold_loads

  subroutine exchange_operands(v)
    integer, intent(in) :: v
    integer :: x
    x = x_of(v)
    x_of(v) = y_of(v)
    y_of(v) = x
  end subroutine exchange_operands

  function reads_memory(v) result(answer)            ! the instruction for v can take its second operand from memory
    integer, intent(in) :: v
    logical :: answer
    integer :: code
    code = code_of(v)
    answer = code == o_add .or. code == o_subtract .or. code == o_multiply .or. code == c_add_subtract
    if (type_of(v) == t_none) return
    if (type_is_real(type_of(v))) then
      answer = answer .or. code == o_divide .or. code == o_smaller .or. code == o_larger
    else
      answer = answer .or. code == o_and .or. code == o_or .or. code == o_xor
      if (type_bytes(type_of(v)) < 4 .and. lanes_of(v) == 0) answer = .false.
      if (code == o_multiply .and. lanes_of(v) > 0) answer = type_bytes(type_of(v)) == 4
    end if
    if (y_of(v) == 0) answer = .false.
  end function reads_memory

  function can_fold_number(w, v, last_change) result(answer)   ! that an instruction spreads over all lanes
    integer, intent(in) :: w, v, last_change
    logical :: answer
    answer = .false.
    if (code_of(w) /= o_load .or. block_of(w) /= block_of(v) .or. lanes_of(w) > 0) return
    if (uses(w) /= 1 .or. place(w) < last_change .or. a_of(w) /= 0 .or. z_of(w) /= 0) return
    answer = type_is_real(type_of(w)) .and. type_of(w) == type_of(v)
  end function can_fold_number

  function can_fold_half(w, v, last_change) result(answer)     ! the second half of a pair
    integer, intent(in) :: w, v, last_change
    logical :: answer
    answer = .false.
    if (code_of(w) /= o_load .or. block_of(w) /= block_of(v)) return
    if (uses(w) /= 1 .or. place(w) < last_change .or. a_of(w) /= 0 .or. z_of(w) /= 0) return
    if (2*max(lanes_of(w), 1) /= lanes_of(v)) return
    answer = type_is_real(type_of(w)) .and. type_bytes(type_of(w)) == 8
  end function can_fold_half

  function can_fold(w, v, last_change) result(answer)
    integer, intent(in) :: w, v, last_change
    logical :: answer
    answer = .false.
    if (code_of(w) == c_pair .and. .not. is_arm64) then        ! two constants, 16 bytes in memory
      if (is_constant(x_of(w)) .and. is_constant(y_of(w))) answer = uses(w) == 1 .and. lanes_of(v) == 2
      return
    end if
    if (code_of(w) == c_numbers) then
      answer = uses(w) == 1 .and. lanes_of(v) == 4
      return
    end if
    if (code_of(w) /= o_load .or. block_of(w) /= block_of(v)) return
    if (uses(w) /= 1 .or. place(w) < last_change .or. a_of(w) /= 0 .or. z_of(w) /= 0) return
    if (lanes_of(w) /= lanes_of(v) .or. type_bytes(type_of(w)) /= type_bytes(type_of(v))) return
    if (lanes_of(w) > 0) then
      answer = (lanes_of(w)*type_bytes(type_of(w)) == 32 .or. lanes_of(w) == 2) .and. .not. is_arm64
    else
      answer = type_is_real(type_of(w)) .eqv. type_is_real(type_of(v))
    end if
  end function can_fold

  subroutine make_room()
    integer :: i
    call grow(uses, values_count + 1)
    call grow(place, values_count + 1)
    call grow(questions, values_count + 1)
    call grow(use_first, values_count + 2)
    call grow(part_first, values_count + 1)
    call grow(part_last, values_count + 1)
    call grow(web, values_count + 1)
    call grow(near, values_count + 1)
    call grow(heir, values_count + 1)
    call grow_long(weight, values_count + 1)
    call grow_long(cost, values_count + 1)
    call grow(web_register, values_count + 1)
    call grow(web_slot, values_count + 1)
    call grow(ranked, values_count + 1)
    call grow(block_begin, block_count + 1)
    call grow(block_stop, block_count + 1)
    call grow(part_in, block_count + 1)
    call grow(stamp, block_count + 1)
    if (allocated(folded)) then
      if (size(folded) < values_count) deallocate (folded)
    end if
    if (.not. allocated(folded)) allocate (folded(2*values_count + 100))
    do i = 1, values_count
      web(i) = i
      near(i) = 0
      heir(i) = 0
      weight(i) = 0
      web_register(i) = -1
      web_slot(i) = 0
      part_first(i) = 0
      part_last(i) = 0
    end do
    do i = 1, block_count
      stamp(i) = 0
    end do
  end subroutine make_room

  ! ------ Places in the program and events

  subroutine number_places()
    integer :: i, b, v, count
    busy_words = 1 + (values_count + 3*order_count)/32         ! each of them has two places
    call grow_long(busy, (registers_count + 3)*busy_words)
    do i = 1, (registers_count + 3)*busy_words
      busy(i) = 0
    end do
    count = 0
    do i = 1, order_count
      b = order(i)
      block_begin(b) = count
      count = count + 2
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == c_phi) then
          place(v) = block_begin(b) - 1
        else
          place(v) = count
          count = count + 2
          if (is_call(v)) call mark_busy(e_call, (place(v)), (place(v)), .true.)
          if (code_of(v) == o_copy_memory .or. code_of(v) == o_clear_memory) call mark_busy(e_copy, (place(v)), (place(v)), .true.)
          if (.not. leaves_spare(v)) call mark_busy(e_spare, (place(v)), (place(v)), .true.)
        end if
        v = next_of(v)
      end do
      count = count + 2                              ! the end uses values at block_stop - 2, phis behind it at block_stop
      block_stop(b) = count
      count = count + 2
    end do
  end subroutine number_places

  ! x86-64: the instructions for v leave rdx as it is, see machine_code.f90. Not so divisions, memory copies and calls
  function leaves_spare(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: code
    answer = .true.
    if (is_arm64) return
    code = code_of(v)
    if (code >= o_constant .and. code <= o_store) return
    if (code >= o_add .and. code <= o_multiply) return
    if (code >= o_divide .and. code <= o_remainder) then
      answer = type_is_real(type_of(v))
      return
    end if
    if (code >= o_and .and. code <= o_convert) return
    if (code == o_square_root .or. code == c_bits .or. code == c_select .or. code == c_fused .or. code == c_quiet) return
    if (code == c_lane .or. code == c_reduce .or. code == o_leading_zeros .or. code == o_smaller .or. code == o_larger) return
    if (lanes_of(v) > 0) then
      if (code /= c_rare .and. code /= c_wide_call) return
    end if
    answer = .false.
  end function leaves_spare

  ! ------ Where values are alive

  subroutine count_use(v, at, b)
    integer, intent(in) :: v, at, b
    use_first(v) = use_first(v) + 1
    use_place(use_first(v) - 1) = at
    use_block(use_first(v) - 1) = b
    weight(v) = weight(v) + frequency(b)
  end subroutine count_use

  subroutine find_uses()
    integer :: i, b, v, k, total, n, p
    do i = 1, values_count
      uses(i) = 0
    end do
    call grow(wanted, values_count + 1)
    do i = 1, values_count
      wanted(i) = -1
    end do
    total = 0
    do i = 1, order_count                            ! numbers first, then places
      b = order(i)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == c_phi) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            if (is_made_again((operand(k)))) cycle
            uses(operand(k)) = uses(operand(k)) + 1
            total = total + 1
          end do
        else
          call list_used(v)
          do k = 1, used_count
            uses(used(k)) = uses(used(k)) + 1
            total = total + 1
          end do
        end if
        v = next_of(v)
      end do
      call list_used_at_end(b)
      do k = 1, used_count
        uses(used(k)) = uses(used(k)) + 1
        total = total + 1
      end do
    end do
    call grow(use_place, total + 1)
    call grow(use_block, total + 1)
    n = 1
    do i = 1, values_count
      use_first(i) = n
      n = n + uses(i)
    end do
    do i = 1, order_count
      b = order(i)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == c_phi) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            if (is_made_again((operand(k)))) cycle
            p = operand_from(k)
            call count_use((operand(k)), (block_stop(p)), p)
          end do
        else
          call list_used(v)
          do k = 1, used_count
            call count_use((used(k)), (place(v)), b)
          end do
          call note_wanted(v)
          if (code_of(v) == c_fused) heir(first_operand(v)) = v
          if ((code_of(v) >= o_add .and. code_of(v) <= o_convert .or. code_of(v) == c_select .or. code_of(v) == c_rare .or. &
               code_of(v) == o_smaller .or. code_of(v) == o_larger) .and. needs_place(v)) then
            heir(x_of(v)) = v
            if (is_commutative(code_of(v))) then
              if (heir(y_of(v)) == 0) heir(y_of(v)) = v
            end if
            if (code_of(v) == c_select) then
              if (heir(y_of(v)) == 0) heir(y_of(v)) = v
            end if
          end if
          if (code_of(v) == c_bits) then             ! in the registers for real numbers it is a copy
            if (lanes_of(x_of(v)) > 0 .or. lanes_of(v) > 0 .and. type_is_real(type_of(x_of(v)))) heir(x_of(v)) = v
          end if
        end if
        v = next_of(v)
      end do
      call list_used_at_end(b)
      do k = 1, used_count
        call count_use((used(k)), block_stop(b) - 2, b)
      end do
      if (end_kind(b) == e_return .and. end_value(b) > 0) call want((end_value(b)), argument_register(0))
    end do
    do i = 1, values_count                           ! back to the first use
      use_first(i) = use_first(i) - uses(i)
    end do
  end subroutine find_uses

  ! Arguments, parameters and results have fixed registers. A value that gets its own there needs no copy
  subroutine note_wanted(v)
    integer, intent(in) :: v
    integer :: k
    if (code_of(v) == c_given .and. n_of(v) == 1) call want(v, argument_register(a_of(v)))
    if (code_of(v) /= o_call .and. code_of(v) /= o_call_address) return
    do k = 0, min(y_of(v), register_arguments) - 1   ! the last operand is the first argument
      call want((operand(x_of(v) + y_of(v) - 1 - k)), argument_register(k))
    end do
    call want(v, argument_register(0))
  end subroutine note_wanted

  subroutine want(v, r)
    integer, intent(in) :: v, r
    if (wanted(v) < 0 .and. .not. type_is_real(type_of(v))) wanted(v) = r
  end subroutine want

  subroutine add_part(v, b, from, to)
    integer, intent(in) :: v, b, from, to
    parts = parts + 1
    call grow(part_from, parts)
    call grow(part_to, parts)
    call grow(part_block, parts)
    call grow(part_next, parts)
    call grow(part_of, parts)
    part_of(parts) = v
    part_from(parts) = from
    part_to(parts) = to
    part_block(parts) = b
    part_next(parts) = 0
    if (part_first(v) == 0) part_first(v) = parts
    if (part_last(v) > 0) part_next(part_last(v)) = parts
    part_last(v) = parts
    part_in(b) = parts
    stamp(b) = v
  end subroutine add_part

  subroutine find_life(v)
    integer, intent(in) :: v
    integer :: home, k, b, i, p, count
    home = block_of(v)
    call add_part(v, home, place(v) + 1, place(v) + 2)
    do k = use_first(v), use_first(v) + uses(v) - 1
      b = use_block(k)
      if (stamp(b) == v) then
        part_to(part_in(b)) = max(part_to(part_in(b)), use_place(k))
        cycle
      end if
      call add_part(v, b, (block_begin(b)), (use_place(k)))
      count = 1
      waiting(1) = b
      do while (count > 0)                           ! alive at the end of all blocks before
        b = waiting(count)
        count = count - 1
        do i = before_first(b), before_first(b) + before_count(b) - 1
          p = before(i)
          if (stamp(p) == v) then
            part_to(part_in(p)) = block_stop(p) + 1
            cycle
          end if
          call add_part(v, p, (block_begin(p)), block_stop(p) + 1)
          count = count + 1
          call grow(waiting, count)
          waiting(count) = p
        end do
      end do
    end do
  end subroutine find_life

  ! ------ Webs

  function meet(a, b) result(answer)                 ! two webs are alive at the same time
    integer, intent(in) :: a, b
    logical :: answer
    integer :: p, q
    answer = .true.
    marks = marks + 1
    p = part_first(a)
    do while (p > 0)
      if (stamp(part_block(p)) /= -marks) then
        stamp(part_block(p)) = -marks
        part_in(part_block(p)) = 0
      end if
      taken_next(p) = part_in(part_block(p))
      part_in(part_block(p)) = p
      p = part_next(p)
    end do
    q = part_first(b)
    do while (q > 0)
      if (stamp(part_block(q)) == -marks) then
        p = part_in(part_block(q))
        do while (p > 0)
          if (part_from(p) < part_to(q) .and. part_from(q) < part_to(p)) return
          p = taken_next(p)
        end do
      end if
      q = part_next(q)
    end do
    answer = .false.
  end function meet

  subroutine join_webs()                             ! those of the innermost loops first
    integer :: i, b, v, k, level, a, c
    do level = 8, 0, -1
      do i = 1, order_count
        b = order(i)
        if (min((loop_depth(b)), 8) /= level) cycle
        v = first_of(b)
        do while (v > 0)
          if (code_of(v) /= c_phi) exit
          do k = x_of(v) + y_of(v) - 1, x_of(v), -1
            c = operand(k)
            if (.not. needs_place(c)) cycle
            if (code_of(c) == o_constant .or. code_of(c) == o_address .or. code_of(c) == o_procedure_address) cycle
            if (is_wide_number(c)) cycle
            a = web_of(v)
            c = web_of(c)
            if (a == c) cycle
            if (meet(a, c)) then
              near(a) = c
              near(c) = a
              cycle
            end if
            web(c) = a
            part_next(part_last(a)) = part_first(c)
            part_last(a) = part_last(c)
            weight(a) = weight(a) + weight(c)
          end do
          v = next_of(v)
        end do
      end do
    end do
  end subroutine join_webs

  ! ------ Choice

  subroutine rank_webs()                             ! by weight for their length, sorted in a heap
    integer :: i, k
    webs = 0
    do i = 1, values_count
      if (part_first(i) == 0) cycle
      if (web(i) /= i) cycle
      webs = webs + 1
      ranked(webs) = i
      if (is_wide_number(i)) weight(i) = (weight(i) + 3)/4     ! most instructions take it from memory as fast as from a register
      cost(i) = min(weight(i), 1099511627776_int64)
      weight(i) = min(weight(i), 1099511627776_int64)*4096/length_of(i)
    end do
    do i = webs/2, 1, -1
      call sink(i, webs)
    end do
    do i = webs, 2, -1
      k = ranked(1)
      ranked(1) = ranked(i)
      ranked(i) = k
      call sink(1, i - 1)
    end do
  end subroutine rank_webs

  function is_later(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = weight(a) < weight(b)
    if (weight(a) == weight(b)) answer = a > b
  end function is_later

  subroutine sink(start, last)
    integer, intent(in) :: start, last
    integer :: i, k, moved
    i = start
    moved = ranked(i)
    do while (2*i <= last)
      k = 2*i
      if (k < last) then
        if (is_later((ranked(k + 1)), (ranked(k)))) k = k + 1
      end if
      if (.not. is_later((ranked(k)), moved)) exit
      ranked(i) = ranked(k)
      i = k
    end do
    ranked(i) = moved
  end subroutine sink

  subroutine find_all_events()
    integer :: i
    logical :: has_call, has_copy, has_spare
    if (allocated(meets_call)) then
      if (size(meets_call) < values_count) deallocate (meets_call, meets_copy, meets_spare)
    end if
    if (.not. allocated(meets_call)) allocate (meets_call(2*values_count + 100), &
      meets_copy(2*values_count + 100), meets_spare(2*values_count + 100))
    do i = 1, webs
      call find_events((ranked(i)), has_call, has_copy, has_spare)
      meets_call(ranked(i)) = has_call
      meets_copy(ranked(i)) = has_copy
      meets_spare(ranked(i)) = has_spare
    end do
  end subroutine find_all_events

  subroutine find_events(w, has_call, has_copy, has_spare)      ! while the web is alive
    integer, intent(in) :: w
    logical, intent(out) :: has_call, has_copy, has_spare
    integer :: p
    has_call = .false.
    has_copy = .false.
    has_spare = .false.
    p = part_first(w)
    do while (p > 0)
      call add_events(p, has_call, has_copy, has_spare)
      p = part_next(p)
    end do
  end subroutine find_events

  subroutine add_events(p, has_call, has_copy, has_spare)
    integer, intent(in) :: p
    logical, intent(inout) :: has_call, has_copy, has_spare
    integer :: first, last
    first = part_from(p) + 1
    last = part_to(p)
    if (.not. has_call) has_call = is_busy(e_call, first, last - 1)
    if (.not. has_copy) has_copy = is_busy(e_copy, first, last - 1)
    if (.not. has_spare) has_spare = is_busy(e_spare, first, last)             ! also what is used there for the last time
  end subroutine add_events

  function is_free(w, r) result(answer)
    integer, intent(in) :: w, r
    logical :: answer
    integer :: p
    answer = .false.
    p = part_first(w)
    do while (p > 0)
      if (is_busy(r, (part_from(p)), part_to(p) - 1)) return
      p = part_next(p)
    end do
    answer = .true.
  end function is_free

  function is_busy(r, from, to) result(answer)       ! register r at one of these places
    integer, intent(in) :: r, from, to
    logical :: answer
    integer :: i, first, last
    answer = .true.
    first = r*busy_words + 1 + from/64
    last = r*busy_words + 1 + to/64
    do i = first, last
      if (iand(busy(i), bits_within(i - first, last - i, from, to)) /= 0) return
    end do
    answer = .false.
  end function is_busy

  ! In a word of `busy` those from place from to place to, if so many words of this stretch come before it and behind it
  subroutine mark_busy(r, from, to, is_taken_now)
    integer, intent(in) :: r, from, to
    logical, intent(in) :: is_taken_now
    integer :: i, first, last
    integer(int64) :: bits
    first = r*busy_words + 1 + from/64
    last = r*busy_words + 1 + to/64
    do i = first, last
      bits = bits_within(i - first, last - i, from, to)
      if (is_taken_now) busy(i) = ior(busy(i), bits)
      if (.not. is_taken_now) busy(i) = iand(busy(i), ieor(bits, -1_int64))
    end do
  end subroutine mark_busy

  subroutine take(w, r)
    integer, intent(in) :: w, r
    integer :: p, k
    web_register(w) = r
    is_taken(r + 1) = .true.
    p = part_first(w)
    do while (p > 0)
      k = r + 1 + registers_count*(part_block(p) - 1)
      taken_next(p) = taken_first(k)
      taken_first(k) = p
      call mark_busy(r, (part_from(p)), part_to(p) - 1, .true.)
      p = part_next(p)
    end do
  end subroutine take

  subroutine leave(w)                                ! the register is free again
    integer, intent(in) :: w
    integer :: p, k, q, last
    p = part_first(w)
    do while (p > 0)
      k = web_register(w) + 1 + registers_count*(part_block(p) - 1)
      last = 0
      q = taken_first(k)
      do while (q /= p)
        last = q
        q = taken_next(q)
      end do
      if (last == 0) taken_first(k) = taken_next(p)
      if (last > 0) taken_next(last) = taken_next(p)
      call mark_busy((web_register(w)), (part_from(p)), part_to(p) - 1, .false.)
      p = part_next(p)
    end do
    web_register(w) = -1
  end subroutine leave

  ! The webs in the way of w in register r. total: what it costs if they stand in memory. It stops at the limit
  subroutine find_in_the_way(w, r, limit, count, total)
    integer, intent(in) :: w, r
    integer(int64), intent(in) :: limit
    integer, intent(out) :: count
    integer(int64), intent(out) :: total
    integer :: p, q, other, i
    logical :: is_new
    count = 0
    total = 0
    p = part_first(w)
    do while (p > 0)
      q = taken_first(r + 1 + registers_count*(part_block(p) - 1))
      do while (q > 0)
        if (part_from(p) < part_to(q) .and. part_from(q) < part_to(p)) then
          other = web_of((part_of(q)))
          is_new = .true.
          do i = 1, count
            if (in_the_way(i) == other) is_new = .false.
          end do
          if (is_new) then
            count = count + 1
            call grow(in_the_way, count)
            in_the_way(count) = other
            if (.not. has_another(other, r)) total = total + cost(other)
            if (total >= limit .or. count > most_in_the_way) then
              total = limit
              return
            end if
          end if
        end if
        q = taken_next(q)
      end do
      p = part_next(p)
    end do
  end subroutine find_in_the_way

  function has_another(w, r) result(answer)          ! w finds a free register besides r
    integer, intent(in) :: w, r
    logical :: answer
    integer :: k, q
    answer = .true.
    do k = 1, most_candidates
      q = candidate(w, k)
      if (q < 0) exit
      if (q == r) cycle
      if (may_have(w, q, (meets_call(w)), (meets_copy(w)), (meets_spare(w)))) return
    end do
    answer = .false.
  end function has_another

  ! A web that is used often gets the register of others that together are used less. They look for another one. What stands in
  ! memory becomes cheaper each time, so this ends
  subroutine move_others()
    integer :: i, k, w, r, best, count, first, total_webs
    integer(int64) :: total, least
    total_webs = 0
    do i = 1, webs
      if (web_register(ranked(i)) >= 0) cycle
      total_webs = total_webs + 1
      call grow(homeless, total_webs)
      homeless(total_webs) = ranked(i)
    end do
    first = 1
    do while (first <= total_webs .and. first < 4*webs + 100)
      w = homeless(first)
      first = first + 1
      if (web_register(w) >= 0) cycle
      call choose_register(w)
      if (web_register(w) >= 0) cycle
      least = cost(w)
      best = -1
      do k = 1, most_candidates
        r = candidate(w, k)
        if (r < 0) exit
        if (.not. is_allowed(w, r, (meets_call(w)), (meets_copy(w)), (meets_spare(w)))) cycle
        call find_in_the_way(w, r, least, count, total)
        if (total < least) then
          least = total
          best = r
        end if
      end do
      if (best < 0) cycle
      call find_in_the_way(w, best, (cost(w)), count, total)
      do i = 1, count
        call leave((in_the_way(i)))
      end do
      call take(w, best)
      do i = 1, count
        call choose_register((in_the_way(i)))
        if (web_register(in_the_way(i)) >= 0) cycle
        total_webs = total_webs + 1
        call grow(homeless, total_webs)
        homeless(total_webs) = in_the_way(i)
      end do
    end do
  end subroutine move_others

  ! A value and its copy never differ, so they can have the same register at the same time
  subroutine share_registers()
    integer :: i, v
    call grow(shared, values_count + 1)
    do i = 1, values_count
      shared(i) = 0
    end do
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        if (code_of(v) == c_bits .and. lanes_of(v) == 0) call share_register(v, (x_of(v)))
        v = next_of(v)
      end do
    end do
  end subroutine share_registers

  subroutine share_register(w, v)                    ! w: a copy of v. v moves to the register of w
    integer, intent(in) :: w, v
    integer :: p, q, r, all
    logical :: is_common
    if (type_of(v) /= type_of(w) .or. .not. needs_place(v)) return
    if (web_of(v) /= v .or. register_of(v) < 0 .or. lanes_of(v) > 0) return
    all = web_of(w)
    r = web_register(all)
    if (r < 0 .or. r == web_register(v) .or. all == v .or. shared(v) == 1) return
    if (.not. is_allowed(v, r, (meets_call(v)), (meets_copy(v)), (meets_spare(v)))) return
    p = part_first(v)
    do while (p > 0)
      if (part_of(p) /= v) return
      q = part_first(all)
      do while (q > 0)
        if (part_of(q) /= w .and. part_block(q) == part_block(p)) return
        q = part_next(q)
      end do
      p = part_next(p)
    end do
    call leave(all)
    is_common = is_free(v, r)
    if (is_common) then
      call leave(v)
      call take(v, r)
      shared(v) = 1                                  ! to leave it would free places of the other
      shared(all) = 1
    end if
    call take(all, r)
  end subroutine share_register

  function is_in_real_register(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = type_is_real(type_of(v)) .or. lanes_of(v) > 0
  end function is_in_real_register

  function candidate(w, k) result(r)                 ! the register to try as number k, -1: no more
    integer, intent(in) :: w, k
    integer :: r
    if (is_in_real_register(w)) then
      r = real_register(k, wide_used)
    else
      r = whole_register(k)
    end if
  end function candidate

  function is_allowed(w, r, has_call, has_copy, has_spare) result(answer)
    integer, intent(in) :: w, r
    logical, intent(in) :: has_call, has_copy, has_spare
    logical :: answer
    answer = .false.
    if (r < 0) return
    if (is_in_real_register(w) .neqv. holds_reals(r)) return
    if (has_call .and. .not. is_kept(r)) return
    if (returns_twice .and. is_kept(r)) return
    if (has_copy .and. is_changed_by_copy(r)) return
    if (has_spare .and. is_spare(r)) return
    answer = .true.
  end function is_allowed

  function may_have(w, r, has_call, has_copy, has_spare) result(answer)
    integer, intent(in) :: w, r
    logical, intent(in) :: has_call, has_copy, has_spare
    logical :: answer
    answer = is_allowed(w, r, has_call, has_copy, has_spare)
    if (answer) answer = is_free(w, r)
  end function may_have

  function first_operand(v) result(x)                ! whose register can become that of the result, 0: none
    integer, intent(in) :: v
    integer :: x, y
    x = 0
    if (.not. has_list(code_of(v))) x = x_of(v)
    if (code_of(v) == c_select .or. is_commutative(code_of(v))) then           ! rather the one that ends here
      y = y_of(v)
      if (needs_place(y) .and. .not. folded(y)) then
        if (uses(y) < uses(x) .or. .not. needs_place(x)) x = y
      end if
    end if
    if (code_of(v) == c_fused) then                  ! mostly a sum in a loop
      if (.not. folded(z_of(v))) x = z_of(v)
    end if
  end function first_operand

  subroutine choose_register(w)
    integer, intent(in) :: w
    logical :: has_call, has_copy, has_spare
    integer :: k, r, v, step, suits, most, best, x, others, most_others
    has_call = meets_call(w)
    has_copy = meets_copy(w)
    has_spare = meets_spare(w)
    if (near(w) > 0) then
      r = web_register(web_of((near(w))))
      if (may_have(w, r, has_call, has_copy, has_spare)) then
        call take(w, r)
        return
      end if
    end if
    if (wanted(w) >= 0) then
      if (may_have(w, (wanted(w)), has_call, has_copy, has_spare)) then
        call take(w, (wanted(w)))
        return
      end if
    end if
    v = w                                            ! the register of the first operand saves a copy
    x = first_operand(v)
    if (x > 0) then
      if (needs_place(x)) then
        r = web_register(web_of(x))
        if (may_have(w, r, has_call, has_copy, has_spare)) then
          call take(w, r)
          return
        end if
      end if
    end if
    if (heir(w) > 0) then                            ! the same from the other side
      r = web_register(web_of((heir(w))))
      if (may_have(w, r, has_call, has_copy, has_spare)) then
        call take(w, r)
        return
      end if
    end if
    best = -1
    most = -1
    most_others = -1
    do k = 1, most_candidates                                     ! one that also suits those that could go on in it
      r = candidate(w, k)
      if (r < 0) exit
      if (.not. may_have(w, r, has_call, has_copy, has_spare)) cycle
      suits = 0
      v = w
      do step = 1, 4
        v = heir(v)
        if (v == 0) exit
        v = web_of(v)
        if (web_register(v) >= 0) exit
        if (.not. may_have(v, r, (meets_call(v)), (meets_copy(v)), (meets_spare(v)))) exit
        suits = suits + 1
      end do
      v = w
      do step = 1, 3
        x = first_operand(v)
        if (x == 0) exit
        if (.not. needs_place(x)) exit
        v = web_of(x)
        if (web_register(v) >= 0) exit
        if (.not. may_have(v, r, (meets_call(v)), (meets_copy(v)), (meets_spare(v)))) exit
        suits = suits + 1
      end do
      if (suits < most) cycle
      others = company(w, r)
      if (suits > most .or. others > most_others) then
        most = suits
        most_others = others
        best = r
      end if
    end do
    if (best >= 0) call take(w, best)
  end subroutine choose_register

  ! In how many of its blocks, of the first few, w would share the register r with others. So values with a short life take few
  ! registers and leave the rest to those with a long one
  function company(w, r) result(count)
    integer, intent(in) :: w, r
    integer :: count, p, steps
    count = 0
    p = part_first(w)
    do steps = 1, 8
      if (p == 0) exit
      if (taken_first(r + 1 + registers_count*(part_block(p) - 1)) > 0) count = count + 1
      p = part_next(p)
    end do
  end function company

  subroutine find_four_slots(from, last)             ! that are free at this place, last is a multiple of 4
    integer, intent(in) :: from
    integer, intent(out) :: last
    integer :: k
    logical :: is_free
    last = 4
    do while (last < slots + 4)
      is_free = .not. returns_twice
      do k = last - 3, min(last, slots)
        if (free_at(k) > from) is_free = .false.
      end do
      if (is_free) exit
      last = last + 4
    end do
    if (last <= slots) return
    call grow(free_at, last)
    do k = slots + 1, last
      free_at(k) = 0
    end do
    slots = last
  end subroutine find_four_slots

  function is_parameter(v) result(answer)            ! the number that the procedure got, which fills its place
    integer, intent(in) :: v
    logical :: answer
    answer = code_of(v) == c_given .and. n_of(v) == 1
    if (answer) return
    if (code_of(v) /= o_load .or. index_of(v) /= 0 .or. n_of(v) /= 0) return
    if (code_of(x_of(v)) /= o_parameter .or. type_bytes(type_of(v)) /= 8) return
    answer = n_of(x_of(v)) == 0
  end function is_parameter

  function has_fixed_parameters() result(answer)     ! nothing but loads uses their places
    logical :: answer
    integer :: i, k, v
    answer = .false.
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        do k = 1, places_in(v)
          if (is_place((operand_at(v, k))) .and. (k > 1 .or. code_of(v) /= o_load)) return
        end do
        v = next_of(v)
      end do
      if (is_place((end_value(order(i))))) return
    end do
    answer = .true.
  end function has_fixed_parameters

  function is_place(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (v > 0) answer = code_of(v) == o_parameter
  end function is_place

  function stays_given(v) result(answer)             ! v needs no instruction, its parameter is the slot
    integer, intent(in) :: v
    logical :: answer
    answer = register_of(v) < 0 .and. slot_of(v) > given_slot
  end function stays_given

  subroutine choose_slots()                          ! webs without a register: a place in memory, again free behind their last use
    integer :: i, k, w, count, p, moved, gap
    logical :: keeps_parameters
    count = 0
    slots = 0
    has_wide_slots = .false.
    do i = 1, webs
      if (web_register(ranked(i)) >= 0 .or. is_wide_number(ranked(i))) cycle
      if (code_of(ranked(i)) /= o_constant .and. code_of(ranked(i)) /= o_address .and. &
          code_of(ranked(i)) /= o_procedure_address) count = count + 1
    end do
    if (count == 0) return
    call grow(free_at, count)
    call grow(first_place, count)
    call grow(last_place, count)
    call grow(list, count)
    count = 0
    do i = 1, webs
      w = ranked(i)
      if (is_wide_number(w)) cycle
      if (web_register(w) >= 0 .or. code_of(w) == o_constant .or. code_of(w) == o_address .or. &
          code_of(w) == o_procedure_address) cycle
      count = count + 1
      list(count) = count
      p = part_first(w)
      first_place(count) = part_from(p)
      last_place(count) = part_to(p)
      do while (p > 0)
        first_place(count) = min(first_place(count), part_from(p))
        last_place(count) = max(last_place(count), part_to(p))
        p = part_next(p)
      end do
      near(count) = w
    end do
    keeps_parameters = .not. returns_twice
    do i = 1, count
      if (lanes_of(near(i)) > 0) keeps_parameters = .false.          ! the frame begins elsewhere
    end do
    if (keeps_parameters) keeps_parameters = has_fixed_parameters()
    gap = count/2                                    ! sorted by their beginning, after Shell
    do while (gap > 0)
      do i = gap + 1, count
        moved = list(i)
        k = i - gap
        do while (k > 0)
          if (first_place(list(k)) < first_place(moved) .or. &
              (first_place(list(k)) == first_place(moved) .and. list(k) < moved)) exit
          list(k + gap) = list(k)
          k = k - gap
        end do
        list(k + gap) = moved
      end do
      gap = gap/2
    end do
    do i = 1, count
      if (lanes_of(near(list(i))) > 0) then          ! the last of the four has the lowest address
        has_wide_slots = .true.
        call find_four_slots(first_place(list(i)), p)
        do k = p - 3, p
          free_at(k) = last_place(list(i))
        end do
        web_slot(near(list(i))) = p
        cycle
      end if
      if (keeps_parameters .and. is_parameter(near(list(i)))) then
        w = x_of(near(list(i)))
        if (w == 0) w = near(list(i))
        web_slot(near(list(i))) = given_slot + 16 + 8*a_of(w)
        cycle
      end if
      p = 0
      do k = 1, slots
        if (free_at(k) <= first_place(list(i)) .and. .not. returns_twice) then
          p = k
          exit
        end if
      end do
      if (p == 0) then
        slots = slots + 1
        p = slots
        call grow(free_at, slots)
      end if
      free_at(p) = last_place(list(i))
      web_slot(near(list(i))) = p
    end do
  end subroutine choose_slots

  subroutine assign_registers()
    integer :: i, b, v
    call make_room()
    call fold_comparisons()
    call number_places()
    call fold_loads()
    call find_frequencies()
    call find_uses()
    parts = 0
    marks = 0
    call grow(waiting, block_count + 1)
    do i = 1, order_count
      b = order(i)
      v = first_of(b)
      do while (v > 0)
        if (needs_place(v)) then
          weight(v) = weight(v) + frequency(b)
          call find_life(v)
        end if
        v = next_of(v)
      end do
    end do
    call grow(taken_next, parts + 1)
    call join_webs()
    call rank_webs()
    call grow(taken_first, registers_count*block_count)
    do i = 1, registers_count*block_count
      taken_first(i) = 0
    end do
    do i = 1, registers_count
      is_taken(i) = returns_twice .and. is_kept(i - 1)         ! the other return does not bring them back
    end do
    call find_all_events()
    do i = 1, webs
      call choose_register((ranked(i)))
    end do
    call move_others()
    call share_registers()
    call choose_slots()
    call stay_in_loops()
    call stay_in_blocks()
  end subroutine assign_registers

  ! ------ A register for a loop

  ! A web that stands in memory gets a register for a loop in which one is free: loaded at the end of the block in front, and stored
  ! where each way out begins if the loop changes it. The outermost loop that has one counts. Between enter_block and leave_block
  ! register_of answers for this block. If none is free, a web that the loop does not use gives its own away: stored in front of the
  ! loop, and loaded again on each way out that needs it
  subroutine stay_in_loops()
    integer :: i, w, p, h, level
    logical :: has_more
    stays = 0
    call grow(stay_first, block_count + 1)
    call grow(stay_in, block_count + 1)
    call grow(tried, block_count + 1)
    call grow(needed_by, block_count + 1)
    do i = 1, block_count
      stay_first(i) = 0
      stay_in(i) = 0
      tried(i) = 0
      needed_by(i) = 0
    end do
    do i = 1, block_count                            ! each question climbs the loops, and generated programs can have hundreds
      if (loop_head(i) == 0) cycle
      if (loop_depth(loop_head(i)) > deepest_nest) return
    end do
    do i = 1, webs
      w = ranked(i)
      if (web_register(w) >= 0 .or. web_slot(w) == 0 .or. lanes_of(w) > 0) cycle
      if (stays == most_stays) return
      call note_loops_of(w)
      do level = 1, 8
        has_more = .false.
        p = part_first(w)
        do while (p > 0)
          h = loop_at((part_block(p)), level)
          p = part_next(p)
          if (h == 0) cycle
          has_more = .true.
          if (tried(h) == i) cycle
          tried(h) = i
          if (needed_by(h) /= w) cycle
          if (loop_before(h) > 0) then
            if (has_stay((loop_before(h)), w)) cycle
          end if
          call try_to_stay(w, h)
        end do
        if (.not. has_more) exit
      end do
    end do
  end subroutine stay_in_loops

  ! A web in memory that one block needs several times and does not set is loaded once at its beginning, if a register is free there.
  ! stay_loop is -block
  subroutine stay_in_blocks()
    integer :: i, w, p, b
    do i = 1, block_count
      tried(i) = 0                                   ! now: how often the block uses the web
    end do
    do i = 1, webs
      w = ranked(i)
      if (web_register(w) >= 0 .or. web_slot(w) == 0 .or. lanes_of(w) > 0) cycle
      if (stays == most_stays) return
      call count_in_blocks(w, 1)
      p = part_first(w)
      do while (p > 0)
        b = part_block(p)
        if (tried(b) >= least_uses .and. part_from(p) <= block_begin(b)) call try_in_block(w, p, b)
        p = part_next(p)
      end do
      call count_in_blocks(w, 0)
    end do
  end subroutine stay_in_blocks

  subroutine count_in_blocks(w, factor)              ! the uses of w, 0: back to nothing
    integer, intent(in) :: w, factor
    integer :: round, p, v, last, k
    do round = 1, 2
      last = 0
      p = part_first(w)
      do while (p > 0)
        v = part_of(p)
        p = part_next(p)
        if (v == last) cycle
        last = v
        if (round == 1) then
          do k = use_first(v), use_first(v) + uses(v) - 1
            tried(use_block(k)) = factor*(tried(use_block(k)) + 1)
          end do
        else
          tried(block_of(v)) = -factor
          if (code_of(v) /= c_phi) cycle
          do k = x_of(v), x_of(v) + y_of(v) - 1
            tried(operand_from(k)) = -factor         ! sets it at its end
          end do
        end if
      end do
    end do
  end subroutine count_in_blocks

  function free_register(w, p) result(r)             ! for the part p of w alone, -1: none
    integer, intent(in) :: w, p
    integer :: k, r
    logical :: has_call, has_copy, has_spare
    has_call = .false.
    has_copy = .false.
    has_spare = .false.
    call add_events(p, has_call, has_copy, has_spare)
    do k = 1, most_candidates
      r = candidate(w, k)
      if (r < 0) return
      if (is_allowed(w, r, has_call, has_copy, has_spare)) then
        if (.not. is_busy(r, (part_from(p)), part_to(p) - 1)) return
      end if
    end do
    r = -1
  end function free_register

  subroutine try_in_block(w, p, b)                   ! p: the only part of w in b
    integer, intent(in) :: w, p, b
    integer :: r
    tried(b) = 0
    if (loop_head(b) > 0) then
      if (has_stay((loop_head(b)), w)) return
    end if
    r = free_register(w, p)
    if (r < 0) return
    call open_stay(w, r, -b)
    stay_changes(stays) = 0
    stay_comes_in(stays) = 1
    stay_host(stays) = 0
    stay_next(stays) = stay_in(b)
    stay_in(b) = stays
    call take_part(p, r)
  end subroutine try_in_block

  subroutine open_stay(w, r, h)
    integer, intent(in) :: w, r, h
    stays = stays + 1
    call grow(stay_web, stays)
    call grow(stay_register, stays)
    call grow(stay_next, stays)
    call grow(stay_changes, stays)
    call grow(stay_comes_in, stays)
    call grow(stay_host, stays)
    call grow(stay_loop, stays)
    stay_web(stays) = w
    stay_register(stays) = r
    stay_loop(stays) = h
    is_taken(r + 1) = .true.
  end subroutine open_stay

  subroutine take_part(p, r)
    integer, intent(in) :: p, r
    integer :: e
    e = r + 1 + registers_count*(part_block(p) - 1)
    taken_next(p) = taken_first(e)
    taken_first(e) = p
    call mark_busy(r, (part_from(p)), part_to(p) - 1, .true.)
  end subroutine take_part

  subroutine note_loops_of(w)                        ! those that set or use the web
    integer, intent(in) :: w
    integer :: p, v, last, k
    last = 0
    p = part_first(w)
    do while (p > 0)
      v = part_of(p)
      if (v /= last) then
        last = v
        call note_loops_around((block_of(v)), w)
        do k = use_first(v), use_first(v) + uses(v) - 1
          call note_loops_around((use_block(k)), w)
        end do
      end if
      p = part_next(p)
    end do
  end subroutine note_loops_of

  subroutine note_loops_around(b, w)
    integer, intent(in) :: b, w
    integer :: h
    h = loop_head(b)
    do while (h > 0)
      if (needed_by(h) == w) return
      needed_by(h) = w
      h = loop_before(h)
    end do
  end subroutine note_loops_around

  function loop_at(b, level) result(h)               ! the loop around b with this depth, 0: none
    integer, intent(in) :: b, level
    integer :: h
    h = loop_head(b)
    if (h == 0) return
    if (loop_depth(h) < level) then
      h = 0
      return
    end if
    do while (loop_depth(h) > level)
      h = loop_before(h)
    end do
  end function loop_at

  function has_stay(inner, w) result(answer)         ! in this loop or one around it
    integer, intent(in) :: inner, w
    logical :: answer
    integer :: h, k
    answer = .true.
    h = inner
    do while (h > 0)
      k = stay_first(h)
      do while (k > 0)
        if (stay_web(k) == w) return
        k = stay_next(k)
      end do
      h = loop_before(h)
    end do
    answer = .false.
  end function has_stay

  subroutine try_to_stay(w, h)
    integer, intent(in) :: w, h
    integer :: p, k, r, v, last, front, changes, comes_in, host, best, best_host
    integer(int64) :: gain, price, least
    logical :: has_call, has_copy, has_spare
    front = only_way_in(h)
    if (front == 0) return
    gain = 0
    changes = 0
    comes_in = 0
    has_call = .false.
    has_copy = .false.
    has_spare = .false.
    last = 0
    p = part_first(w)
    do while (p > 0)
      v = part_of(p)
      if (v /= last) then
        last = v
        if (is_within((loop_head(block_of(v))), h)) then
          changes = 1
          gain = gain + frequency(block_of(v))
        end if
        do k = use_first(v), use_first(v) + uses(v) - 1
          if (is_within((loop_head(use_block(k))), h)) gain = gain + frequency(use_block(k))
        end do
      end if
      if (is_within((loop_head(part_block(p))), h)) then
        if (part_block(p) == h .and. part_from(p) <= block_begin(h)) comes_in = 1
        call add_events(p, has_call, has_copy, has_spare)
      end if
      p = part_next(p)
    end do
    if (comes_in == 1) gain = gain - frequency(front)
    if (changes == 1) then
      p = part_first(w)
      do while (p > 0)
        if (part_from(p) == block_begin(part_block(p)) .and. is_exit((part_block(p)), h)) then
          if (.not. is_clean_exit((part_block(p)), h)) return
          gain = gain - frequency(part_block(p))
        end if
        p = part_next(p)
      end do
    end if
    if (gain <= 0) return
    best = -1
    best_host = 0
    least = gain
    do k = 1, most_candidates
      r = candidate(w, k)
      if (r < 0) exit
      if (.not. is_allowed(w, r, has_call, has_copy, has_spare)) cycle
      if (is_free_within(w, r, h)) then
        best = r
        best_host = 0
        exit
      end if
      call find_host(w, r, h, front, host, price)
      if (host == 0 .or. price >= least) cycle
      least = price
      best = r
      best_host = host
    end do
    if (best < 0) return
    call open_stay(w, best, h)
    stay_changes(stays) = changes
    stay_comes_in(stays) = comes_in
    stay_host(stays) = best_host
    stay_next(stays) = stay_first(h)
    stay_first(h) = stays
    if (best_host > 0) then
      if (web_slot(best_host) == 0) then
        slots = slots + 1
        web_slot(best_host) = slots
      end if
    end if
    p = part_first(w)
    do while (p > 0)
      if (is_within((loop_head(part_block(p))), h)) call take_part(p, best)
      p = part_next(p)
    end do
  end subroutine try_to_stay

  ! The only web with register r that meets w in the loop h, if the loop neither uses nor changes it. price: of its way to memory
  subroutine find_host(w, r, h, front, host, price)
    integer, intent(in) :: w, r, h, front
    integer, intent(out) :: host
    integer(int64), intent(out) :: price
    integer :: p, q, other, k, v, found
    host = 0
    price = 0
    found = 0
    p = part_first(w)
    do while (p > 0)
      if (is_within((loop_head(part_block(p))), h)) then
        q = taken_first(r + 1 + registers_count*(part_block(p) - 1))
        do while (q > 0)
          if (part_from(p) < part_to(q) .and. part_from(q) < part_to(p)) then
            other = web_of((part_of(q)))
            if (found > 0 .and. other /= found) return
            found = other
          end if
          q = taken_next(q)
        end do
      end if
      p = part_next(p)
    end do
    if (found == 0) return
    if (web_register(found) /= r .or. lanes_of(found) > 0) return           ! itself there only for a loop
    do k = 1, stays
      if (stay_host(k) /= found) cycle
      if (is_within((stay_loop(k)), h) .or. is_within(h, (stay_loop(k)))) return
    end do
    price = frequency(front)
    p = part_first(found)
    do while (p > 0)
      v = part_of(p)
      if (is_within((loop_head(block_of(v))), h)) return
      do k = use_first(v), use_first(v) + uses(v) - 1
        if (is_within((loop_head(use_block(k))), h)) return
      end do
      if (part_from(p) == block_begin(part_block(p)) .and. is_exit((part_block(p)), h)) then
        if (.not. leads_only_from((part_block(p)), h)) return
        if (code_of(v) == c_phi .and. block_of(v) == part_block(p)) return  ! set on the way out of the loop
        price = price + frequency(part_block(p))
      end if
      p = part_next(p)
    end do
    host = found
  end subroutine find_host

  function loads_at(k, b, at_begin) result(w)        ! the web that stay k loads there, 0: none
    integer, intent(in) :: k, b
    logical, intent(in) :: at_begin
    integer :: w
    w = 0
    if (stay_loop(k) < 0) then
      w = stay_web(k)
    else if (at_begin) then
      if (stay_host(k) == 0) return
      if (lives_into((stay_host(k)), b)) w = stay_host(k)
    else if (stay_comes_in(k) == 1) then
      w = stay_web(k)
    end if
  end function loads_at

  function stores_at(k, b, at_begin) result(w)       ! before that
    integer, intent(in) :: k, b
    logical, intent(in) :: at_begin
    integer :: w
    w = 0
    if (at_begin) then
      if (stay_changes(k) == 0) return
      if (lives_into((stay_web(k)), b)) w = stay_web(k)
    else
      w = stay_host(k)
    end if
  end function stores_at

  function is_free_within(w, r, h) result(answer)
    integer, intent(in) :: w, r, h
    logical :: answer
    integer :: p
    answer = .false.
    p = part_first(w)
    do while (p > 0)
      if (is_within((loop_head(part_block(p))), h)) then
        if (is_busy(r, (part_from(p)), part_to(p) - 1)) return
      end if
      p = part_next(p)
    end do
    answer = .true.
  end function is_free_within

  function is_exit(s, h) result(answer)              ! s stands behind the loop h
    integer, intent(in) :: s, h
    logical :: answer
    integer :: k
    answer = .false.
    if (is_within((loop_head(s)), h)) return
    answer = .true.
    do k = before_first(s), before_first(s) + before_count(s) - 1
      if (is_within((loop_head(before(k))), h)) return
    end do
    answer = .false.
  end function is_exit

  function is_clean_exit(s, h) result(answer)        ! only the loop h leads there and nothing happens before its first operation
    integer, intent(in) :: s, h
    logical :: answer
    answer = leads_only_from(s, h)
    if (answer .and. first_of(s) > 0) answer = code_of(first_of(s)) /= c_phi
  end function is_clean_exit

  function leads_only_from(s, h) result(answer)
    integer, intent(in) :: s, h
    logical :: answer
    integer :: k
    answer = .false.
    do k = before_first(s), before_first(s) + before_count(s) - 1
      if (.not. is_within((loop_head(before(k))), h)) return
    end do
    answer = .true.
  end function leads_only_from

  subroutine enter_block(b)
    integer, intent(in) :: b
    integer :: h, k
    if (stays == 0) return
    k = stay_in(b)
    do while (k > 0)
      web_register(stay_web(k)) = stay_register(k)
      k = stay_next(k)
    end do
    h = loop_head(b)
    do while (h > 0)
      k = stay_first(h)
      do while (k > 0)
        web_register(stay_web(k)) = stay_register(k)
        k = stay_next(k)
      end do
      h = loop_before(h)
    end do
  end subroutine enter_block

  subroutine leave_block(b)
    integer, intent(in) :: b
    integer :: h, k
    if (stays == 0) return
    k = stay_in(b)
    do while (k > 0)
      web_register(stay_web(k)) = -1
      k = stay_next(k)
    end do
    h = loop_head(b)
    do while (h > 0)
      k = stay_first(h)
      do while (k > 0)
        web_register(stay_web(k)) = -1
        k = stay_next(k)
      end do
      h = loop_before(h)
    end do
  end subroutine leave_block

  ! Stays that begin at the end of block b, at_begin: that end where b begins. count: they stand in stay_now
  subroutine list_stays(b, at_begin, count)
    integer, intent(in) :: b
    logical, intent(in) :: at_begin
    integer, intent(out) :: count
    integer :: k
    count = 0
    if (stays == 0) return
    call list_stays_of_loops(b, at_begin, count)
    if (.not. at_begin) return
    k = stay_in(b)                                   ! behind what the loops store
    do while (k > 0)
      call add_stay(k, count)
      k = stay_next(k)
    end do
  end subroutine list_stays

  subroutine list_stays_of_loops(b, at_begin, count)
    integer, intent(in) :: b
    logical, intent(in) :: at_begin
    integer, intent(inout) :: count
    integer :: h, k
    if (at_begin) then
      if (before_count(b) == 0) return
      h = loop_head(before(before_first(b)))
    else
      if (successors(b) /= 1) return
      h = to_1(b)
      if (loop_head(h) /= h) return
      if (is_within((loop_head(b)), h)) return
    end if
    do while (h > 0)
      if (at_begin) then
        if (is_within((loop_head(b)), h)) return
        if (.not. leads_only_from(b, h)) then
          h = loop_before(h)
          cycle
        end if
      end if
      k = stay_first(h)
      do while (k > 0)
        if (loads_at(k, b, at_begin) > 0 .or. stores_at(k, b, at_begin) > 0) call add_stay(k, count)
        k = stay_next(k)
      end do
      if (.not. at_begin) return
      h = loop_before(h)
    end do
  end subroutine list_stays_of_loops

  subroutine add_stay(k, count)
    integer, intent(in) :: k
    integer, intent(inout) :: count
    count = count + 1
    call grow(stay_now, count)
    stay_now(count) = k
  end subroutine add_stay

  function lives_into(w, b) result(answer)
    integer, intent(in) :: w, b
    logical :: answer
    integer :: p
    answer = .true.
    p = part_first(w)
    do while (p > 0)
      if (part_block(p) == b .and. part_from(p) == block_begin(b)) return
      p = part_next(p)
    end do
    answer = .false.
  end function lives_into

  ! ------ A second place within a loop

  ! A value that is needed behind a call stands in memory. For a loop without calls it gets a copy, which only has to find a
  ! register for the loop: at the end of the block in front for what comes from outside, and behind the loop for what the loop gives
  subroutine split_at_loops()
    integer :: i, b, v, k, h
    logical :: crosses                               ! a call
    call split_at_calls()
    if (calls == 0) return
    call count_calls()
    call find_quiet_loops()
    if (quiet_loops == 0) return
    call grow(early, values_count + 1)
    call find_last_uses()
    call find_meeting()
    call grow(copies, values_count + 1)
    do i = 1, values_count
      copies(i) = 0
    end do
    values_before = values_count
    do i = 1, order_count
      b = order(i)
      v = first_of(b)
      do while (v > 0)
        if (v > values_before) then                  ! a copy
          v = next_of(v)
          cycle
        end if
        if (code_of(v) == c_phi) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            h = quiet_loop(operand_from(k))
            if (quiet_loop(b) == b) h = b            ! the first value of a counter, too
            crosses = meets(v) == 1                  ! values that phis join get one place
            if (h == b) crosses = code_of(operand(k)) == c_phi .or. meets(operand(k)) == 1
            operand(k) = near_copy((operand(k)), h, crosses)
          end do
        else
          h = quiet_loop(b)
          do k = 1, places_in(v)
            call put_operand(v, k, near_copy((operand_at(v, k)), h, .false.))
          end do
        end if
        v = next_of(v)
      end do
      end_value(b) = near_copy((end_value(b)), (quiet_loop(b)), .false.)
    end do
  end subroutine split_at_loops

  ! A value that is needed before a call and behind it gets a copy for the uses behind it. So only the copy stands in memory, which its
  ! definition stores, and the uses before the call find a register. What the procedure got stands in memory already
  subroutine split_at_calls()
    integer :: i, b, v, w, k, now
    call count_calls()
    if (calls == 0) return
    call grow(early, values_count + 1)
    do i = 1, values_count
      early(i) = 0
    end do
    call find_last_uses()
    call grow(copies, values_count + 1)
    values_before = values_count
    do v = 1, values_before
      copies(v) = 0
      if (early(v) == 0 .or. calls_until(v) == calls_at(v)) cycle
      if (block_of(v) == 0 .or. code_of(v) == c_phi .or. type_of(v) == t_none .or. lanes_of(v) > 0) cycle
      if (is_made_again(v)) cycle
      if (is_parameter(v) .and. code_of(v) == o_load) cycle
      if (code_of(v) == o_constant .or. code_of(v) == o_address .or. code_of(v) == o_procedure_address) cycle
      w = make_value(c_bits, (type_of(v)), v, 0, 0_int64)
      a_of(w) = type_of(v)
      copies(v) = w
      k = v
      do while (code_of(v) == c_given .and. next_of(k) > 0)              ! they all arrive at the same time
        if (code_of(next_of(k)) /= c_given) exit
        k = next_of(k)
      end do
      if (next_of(k) > 0) then
        call link_before(w, (next_of(k)))
      else
        call link_last((block_of(v)), w)
      end if
    end do
    if (values_count == values_before) return
    do i = 1, order_count
      b = order(i)
      v = first_of(b)
      do while (v > 0)
        if (v <= values_before) then                 ! not a copy
          if (code_of(v) == c_phi) then
            do k = x_of(v), x_of(v) + y_of(v) - 1
              operand(k) = late_copy((operand(k)), (operand_from(k)), (block_calls(operand_from(k))))
            end do
          else
            now = calls_at(v)
            if (is_call(v)) now = now - 1
            do k = 1, places_in(v)
              call put_operand(v, k, late_copy((operand_at(v, k)), b, now))
            end do
          end if
        end if
        v = next_of(v)
      end do
      end_value(b) = late_copy((end_value(b)), b, (block_calls(b)))
    end do
  end subroutine split_at_calls

  function late_copy(v, b, now) result(w)            ! v itself for a use with no call since its definition
    integer, intent(in) :: v, b, now
    integer :: w
    w = v
    if (v == 0) return
    if (copies(v) == 0) return
    if (calls_before(v, b, now) > calls_at(v)) w = copies(v)
  end function late_copy

  subroutine count_calls()                           ! calls_at: up to the place of each value
    integer :: i, b, v, h
    calls = 0
    call grow(calls_at, values_count + 1)
    call grow(calls_until, values_count + 1)
    call grow(loop_calls, block_count + 1)
    call grow(loop_first_calls, block_count + 1)
    call grow(block_calls, block_count + 1)
    do i = 1, order_count
      b = order(i)
      loop_first_calls(b) = calls
      v = first_of(b)
      do while (v > 0)
        if (is_call(v)) calls = calls + 1
        calls_at(v) = calls
        calls_until(v) = calls
        v = next_of(v)
      end do
      block_calls(b) = calls
      loop_calls(b) = calls
      h = loop_head(b)
      do while (h > 0)
        loop_calls(h) = calls                        ! the last block of the loop is what counts
        h = loop_before(h)
      end do
    end do
  end subroutine count_calls

  subroutine find_quiet_loops()                      ! for each block the outermost loop around it without a call
    integer :: i, k, b, h, s
    call grow(quiet_loop, block_count + 1)
    call grow(loop_front, block_count + 1)
    call grow(loop_exit, block_count + 1)
    call grow(loud, block_count + 1)
    quiet_loops = 0
    do i = 1, block_count
      loud(i) = 0
      quiet_loop(i) = 0
      loop_front(i) = 0
      loop_exit(i) = 0
    end do
    do i = 1, order_count
      b = order(i)
      if (block_calls(b) == loop_first_calls(b)) cycle
      h = loop_head(b)
      do while (h > 0)
        loud(h) = 1
        h = loop_before(h)
      end do
    end do
    do i = 1, order_count
      b = order(i)
      h = loop_head(b)
      do while (h > 0)
        if (loud(h) == 1) exit
        quiet_loop(b) = h
        h = loop_before(h)
      end do
      if (quiet_loop(b) /= b) cycle
      loop_front(b) = only_way_in(b)
      if (loop_front(b) > 0) quiet_loops = quiet_loops + 1
    end do
    do i = 1, order_count                            ! -1: more than one way out
      b = order(i)
      h = quiet_loop(b)
      if (h == 0) cycle
      do k = 1, successors(b)
        s = successor(b, k)
        if (quiet_loop(s) == h) cycle
        if (loop_exit(h) /= 0 .or. before_count(s) /= 1) then
          loop_exit(h) = -1
        else
          loop_exit(h) = s
        end if
      end do
    end do
  end subroutine find_quiet_loops

  function only_way_in(h) result(front)              ! the block in front of a loop, if it leads only there, otherwise 0
    integer, intent(in) :: h
    integer :: front, k, p
    front = 0
    do k = before_first(h), before_first(h) + before_count(h) - 1
      p = before(k)
      if (is_within((loop_head(p)), h)) cycle
      if (front > 0 .or. successors(p) /= 1) then
        front = 0
        return
      end if
      front = p
    end do
  end function only_way_in

  function is_within(inner, h) result(answer)        ! the loop inner is h or stands in it
    integer, intent(in) :: inner, h
    logical :: answer
    integer :: i
    i = inner
    do while (i > 0 .and. i /= h)
      i = loop_before(i)
    end do
    answer = i > 0
  end function is_within

  subroutine find_last_uses()
    integer :: i, b, v, k
    do i = 1, order_count
      b = order(i)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == c_phi) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            call note_last((operand(k)), (operand_from(k)), (block_calls(operand_from(k))))
          end do
        else
          k = calls_at(v)
          if (is_call(v)) k = k - 1
          call note_uses_of(v, b, k)
        end if
        v = next_of(v)
      end do
      call note_last((end_value(b)), b, (block_calls(b)))
    end do
  end subroutine find_last_uses

  subroutine find_meeting()                          ! from each value to those that phis join with it, until nothing changes
    integer :: i, k, v, x, some, others, round
    logical :: is_changed
    call grow(meets, values_count + 1)
    do i = 1, values_count
      meets(i) = 0
    end do
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        if (calls_until(v) > calls_at(v)) meets(v) = 1
        v = next_of(v)
      end do
    end do
    do round = 1, 10
      is_changed = .false.
      do i = 1, order_count
        v = first_of(order(i))
        do while (v > 0)
          if (code_of(v) /= c_phi) exit
          some = meets(v)
          others = 1 - some
          do k = x_of(v), x_of(v) + y_of(v) - 1
            x = operand(k)
            if (code_of(x) == o_constant) cycle      ! it joins nothing
            some = some + meets(x)
            others = others + 1 - meets(x)
          end do
          if (some > 0 .and. others > 0) then
            is_changed = .true.
            meets(v) = 1
            do k = x_of(v), x_of(v) + y_of(v) - 1
              if (code_of(operand(k)) /= o_constant) meets(operand(k)) = 1
            end do
          end if
          v = next_of(v)
        end do
      end do
      if (.not. is_changed) exit
    end do
  end subroutine find_meeting

  subroutine note_uses_of(v, b, now)
    integer, intent(in) :: v, b, now
    integer :: k
    call list_operands(v)
    do k = 1, listed_count
      call note_last((listed(k)), b, now)
    end do
  end subroutine note_uses_of

  subroutine note_last(v, b, now)
    integer, intent(in) :: v, b, now
    integer :: last
    if (v == 0) return
    last = calls_before(v, b, now)
    if (last == calls_at(v)) early(v) = early(v) + 1
    calls_until(v) = max(calls_until(v), last)
  end subroutine note_last

  function calls_before(v, b, now) result(last)      ! up to a use of v in block b. One in a loop counts until the end of the loop
    integer, intent(in) :: v, b, now
    integer :: last, h, own
    last = now
    own = 0
    if (block_of(v) > 0) own = loop_head(block_of(v))
    if (loop_head(b) == own) return
    h = loop_head(b)
    do while (h > 0)
      if (is_within(own, h)) return
      last = max(last, loop_calls(h))
      h = loop_before(h)
    end do
  end function calls_before

  ! Of v for a use in the quiet loop h, 0: in none. v itself if nothing is won. crosses: its place is needed behind a call
  function near_copy(v, h, crosses) result(w)
    integer, intent(in) :: v, h
    logical, intent(in) :: crosses
    integer :: w, home, at
    w = v
    if (v == 0) return
    if (v > values_before) return
    if (.not. crosses .and. calls_until(v) == calls_at(v)) return
    if (block_of(v) == 0) return
    home = quiet_loop(block_of(v))
    if (home == h) return
    if (type_of(v) == t_none .or. is_made_again(v) .or. lanes_of(v) > 0) return
    if (code_of(v) == o_constant .or. code_of(v) == o_address .or. code_of(v) == o_procedure_address) return
    if (h > 0) then
      at = loop_front(h)
      if (home > 0) return
    else
      at = loop_exit(home)
    end if
    if (at <= 0) return
    if (h == 0 .and. first_of(at) > 0) then
      if (code_of(first_of(at)) == c_phi) return
    end if
    w = copies(v)
    do while (w > 0)
      if (block_of(w) == at) return
      w = copies(w)
    end do
    w = make_value(c_bits, (type_of(v)), v, 0, 0_int64)
    a_of(w) = type_of(v)
    call grow(copies, w)
    copies(w) = copies(v)
    copies(v) = w
    if (h > 0) call link_last(at, w)
    if (h == 0) call link_first(at, w)
  end function near_copy

end module registers
