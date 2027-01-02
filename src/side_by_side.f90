! Several rounds of an outer loop at once, see docs/optimiser.md.
!
! A sum that keeps the order of its terms waits for one addition after the other, whatever the processor could do meanwhile. If the
! rounds of the loop around it do not depend on each other, the sums of several of them run through the inner loop together, each in
! its own order:
!
!   do j = 1, k                            do j = 1, k - 3, 4
!     s = 0                                  s1 = 0 ... s4 = 0
!     do i = 1, n                            do i = 1, n
!       s = s + a(i,j)*w(i)          =>        s1 = s1 + a(i,j)*w(i) ... s4 = s4 + a(i,j+3)*w(i)
!     end do                                 end do
!     c(j) = s                               c(j) = s1 ... c(j+3) = s4
!   end do                                 end do, and what is left as before
!
! If the rounds only differ in elements that follow each other in memory, such as a(j,i) and c(j), some of them become the lanes of a
! register, and several such registers go through the inner loop at once. What is left then goes through one register at a time, and
! the rest of that through pairs of rounds.
module side_by_side
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_none, t_i32, t_i64, o_load, o_store, o_add, o_subtract, o_multiply, o_divide, &
                o_shift_left, o_convert, o_negate, o_square_root, o_equal, o_greater_equal
  use values, only: values_count, code_of, type_of, x_of, y_of, a_of, n_of, block_of, next_of, lanes_of, &
                    first_of, end_kind, end_value, to_1, to_2, make_value, link_last, grow, grow_long, fact_of, fact_outside, &
                    fact_scope, scope_start, final_block, is_pure, is_constant, block_count, wide_name, wide_used, is_waiting, &
                    c_phi, c_splat, c_quiet, e_jump, e_branch, s_nothing
  use operands, only: list_operands, listed, listed_count, places_in, operand_at, put_operand, count_uses
  use edges, only: sequence, reached_count, loop_head, loop_before, before_count, add_from, add_operand
  use loops, only: front_of, is_in_loop, is_outside
  use memory, only: are_distinct, never_changes
  use processor, only: is_arm64, has_avx2
  use vector_loops, only: find_counter, from_round, from_front, rest, counter, limit, first_step, minus_zero
  use vector_code, only: new_blocks, made, whole, compared, long, new_phi, close_phi
  implicit none
  private
  public :: join_rounds

  integer, parameter :: most_rounds = 8, most_copies = 400   ! operations of all copies
  integer, parameter :: enough_sums = 6              ! two fused operations can begin at once and take about four cycles
  integer(int64), parameter :: unknown = 1099511627776_int64
  integer :: head, inner, last                       ! the blocks of the outer loop: what stands in front of the inner one, this, the rest
  integer :: in_loop                                 ! its operations
  integer :: known                                   ! values for which the arrays have room
  logical :: are_counted
  integer, allocatable :: same(:)                    ! 1: each round of the outer loop has the same numbers here
  integer, allocatable :: wait(:)                    ! cycles since the round before in the inner loop, -1: does not need it
  integer, allocatable :: twin(:)                    ! of value v in copy k of a round: at k*known + v
  integer :: lanes                                   ! rounds that one copy does: 1, or as many as a register has lanes
  integer :: sums                                    ! real numbers that the inner loop carries on, in each round
  integer(int64), allocatable :: reach(:)            ! of a whole number: how much more it is in the next round of the outer loop
  integer, allocatable :: spread(:), spread_in(:)    ! the register with v in all lanes, if it is from the loop with this head
  integer, parameter :: p_new = 0, p_finished = -1
  integer, parameter :: p_register = 1, p_pairs = 2, p_four = 4        ! what comes next: one register of lanes, or so many rounds,
  integer, parameter :: p_registers = 5              ! or four registers of lanes
  integer, allocatable :: plan(:)                    ! for an inner loop
  integer :: planned                                 ! blocks that it knows
  integer, allocatable :: uses(:)                    ! of each value behind its loop, once that is known
  integer, allocatable :: is_taken(:)                ! the last inner loop for which take has counted a value
  integer :: needed(4)                               ! registers: 1 and 2 for whole numbers, 3 and 4 for real ones. 1 and 3: in each
                                                     ! round, 2 and 4: for all rounds together

contains

  subroutine join_rounds(is_first, is_changed)       ! fronts of loops are known. is_first: of this procedure
    logical, intent(in) :: is_first
    logical, intent(out) :: is_changed
    integer :: i, count, rounds
    logical :: fits, needs_last
    is_changed = .false.
    if (is_first) planned = 0
    call make_plans()
    are_counted = .false.
    known = values_count                             ! the loops that are looked at never use newer ones
    count = reached_count
    do i = 1, count
      call find_blocks((sequence(i)), fits)
      if (fits) fits = plan(inner) /= p_finished
      if (fits) call find_same(fits)
      if (fits) call find_counter(head, last, fits)
      if (fits .and. rest == 0) fits = is_outside(limit, head)
      if (fits) call check_phis(fits)
      if (fits) call find_reaches()
      if (fits) call check_memory(fits)
      if (.not. fits) cycle
      call find_later_uses(needs_last)
      call find_lanes()
      call choose_rounds(needs_last, rounds)
      if (rounds*lanes < 2) cycle
      call build(rounds, needs_last)
      is_changed = .true.
    end do
  end subroutine join_rounds

  subroutine make_plans()
    integer :: i
    call grow(plan, block_count + 1)
    do i = planned + 1, block_count
      plan(i) = p_new
    end do
    planned = block_count
  end subroutine make_plans

  subroutine find_blocks(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    fits = .false.
    if (loop_head(h) /= h .or. end_kind(h) /= e_jump) return
    head = h
    inner = to_1(h)
    if (loop_head(inner) /= inner .or. inner == h) return
    if (loop_before(inner) /= h .or. end_kind(inner) /= e_branch) return
    last = to_1(inner)
    if (last == inner) last = to_2(inner)
    if (to_1(inner) /= inner .and. to_2(inner) /= inner) return
    if (loop_head(last) /= h .or. last == h .or. end_kind(last) /= e_branch) return
    if ((to_1(last) == h) .eqv. (to_2(last) == h)) return
    if (front_of(h) == 0 .or. before_count(h) /= 2 .or. before_count(inner) /= 2 .or. before_count(last) /= 1) return
    if (end_kind(front_of(h)) /= e_jump) return
    in_loop = 0
    call check_block(h, fits)
    if (fits) call check_block(inner, fits)
    if (fits) call check_block(last, fits)
  end subroutine find_blocks

  subroutine check_block(b, fits)
    integer, intent(in) :: b
    logical, intent(out) :: fits
    integer :: v, code
    fits = .false.
    v = first_of(b)
    do while (v > 0)
      code = code_of(v)
      if (code == c_phi) then
        if (y_of(v) /= 2 .or. b == last) return
      else if (code == o_store) then
        if (b /= last) return
      else if (code /= o_load) then
        if (.not. is_pure(code)) return
      end if
      if (lanes_of(v) > 0) return
      in_loop = in_loop + 1
      v = next_of(v)
    end do
    fits = 2*in_loop <= most_copies
  end subroutine check_block

  ! Sames are found by assuming it of all numbers that the inner loop carries on, until nothing speaks against it
  subroutine find_same(fits)
    logical, intent(out) :: fits
    integer :: v, now
    logical :: is_new
    call grow(same, known + 1)
    call grow(wait, known + 1)
    v = first_of(last)
    do while (v > 0)
      same(v) = 0
      v = next_of(v)
    end do
    v = first_of(head)
    do while (v > 0)
      same(v) = 0
      if (code_of(v) /= c_phi) same(v) = same_by_operands(v)
      v = next_of(v)
    end do
    v = first_of(inner)
    do while (v > 0)
      if (code_of(v) == c_phi) same(v) = same_number(from_front(v, inner))
      v = next_of(v)
    end do
    is_new = .true.
    do while (is_new)
      is_new = .false.
      v = first_of(inner)
      do while (v > 0)
        if (code_of(v) /= c_phi) same(v) = same_by_operands(v)
        v = next_of(v)
      end do
      v = first_of(inner)
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        now = min(same(v), same_number(from_round(v, inner)))
        if (now /= same(v)) is_new = .true.
        same(v) = now
        v = next_of(v)
      end do
    end do
    fits = same_number((end_value(inner))) == 1
  end subroutine find_same

  function same_number(v) result(answer)
    integer, intent(in) :: v
    integer :: answer
    answer = 1
    if (is_within(v)) answer = same(v)
  end function same_number

  function same_by_operands(v) result(answer)
    integer, intent(in) :: v
    integer :: answer, k
    answer = 1
    call list_operands(v)
    do k = 1, listed_count
      if (same_number((listed(k))) == 0) answer = 0
    end do
  end function same_by_operands

  function is_within(v) result(answer)               ! the loop
    integer, intent(in) :: v
    logical :: answer
    integer :: b
    answer = .false.
    if (v == 0) return
    b = block_of(v)
    answer = b == head .or. b == inner .or. b == last
  end function is_within

  ! Either a number that grows by the same step in each round, or one that only the rest of the loop uses, such as a sum over it
  subroutine check_phis(fits)
    logical, intent(out) :: fits
    integer :: v
    fits = .false.
    v = first_of(head)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (step_of(v) == 0) then
        if (is_used_in(head, v) .or. is_used_in(inner, v)) return
      end if
      v = next_of(v)
    end do
    fits = .true.
  end subroutine check_phis

  function step_of(v) result(step)                   ! a value known in front of the loop, 0: none
    integer, intent(in) :: v
    integer :: step, next
    step = 0
    if (type_is_real(type_of(v))) return
    next = from_round(v, last)
    if (code_of(next) /= o_add) return
    if (x_of(next) == v .and. y_of(next) /= v) step = y_of(next)
    if (y_of(next) == v .and. x_of(next) /= v) step = x_of(next)
    if (step == 0) return
    if (.not. is_outside(step, head)) step = 0
  end function step_of

  function is_used_in(b, v) result(answer)
    integer, intent(in) :: b, v
    logical :: answer
    integer :: w, k
    answer = .true.
    w = first_of(b)
    do while (w > 0)
      if (code_of(w) /= c_phi .or. b == inner) then
        call list_operands(w)
        do k = 1, listed_count
          if (listed(k) == v) return
        end do
      end if
      w = next_of(w)
    end do
    answer = .false.
  end function is_used_in

  function reach_of(v) result(r)
    integer, intent(in) :: v
    integer(int64) :: r
    r = 0
    if (is_within(v)) r = reach(v)
  end function reach_of

  subroutine find_reaches()
    call grow_long(reach, known + 1)
    call find_reaches_in(head)
    call find_reaches_in(inner)
    call find_reaches_in(last)
  end subroutine find_reaches

  subroutine find_reaches_in(b)
    integer, intent(in) :: b
    integer :: v
    v = first_of(b)
    do while (v > 0)
      reach(v) = 0
      if (same(v) == 0 .and. .not. type_is_real(type_of(v))) call find_reach(v, b)
      v = next_of(v)
    end do
  end subroutine find_reaches_in

  subroutine find_reach(v, b)
    integer, intent(in) :: v, b
    integer :: code, x
    integer(int64) :: r
    code = code_of(v)
    r = unknown
    if (code == c_phi) then
      if (b == head) then
        x = step_of(v)
        if (x > 0) then
          if (is_constant(x)) r = n_of(x)
        end if
      else
        x = from_round(v, inner)                     ! v + the same in each round
        if (code_of(x) == o_add) then
          if (x_of(x) == v .and. same_number(y_of(x)) == 1) r = reach_of(from_front(v, inner))
          if (y_of(x) == v .and. same_number(x_of(x)) == 1) r = reach_of(from_front(v, inner))
        end if
      end if
    else if (code == o_add) then
      r = reach_of(x_of(v)) + reach_of(y_of(v))
    else if (code == o_subtract) then
      r = reach_of(x_of(v)) - reach_of(y_of(v))
    else if (code == o_convert) then
      if (.not. type_is_real(a_of(v))) r = reach_of(x_of(v))
    else if (code == o_multiply .or. code == o_shift_left) then
      if (is_constant(y_of(v)) .and. abs(n_of(y_of(v))) < 100000 .and. abs(reach_of(x_of(v))) < 100000) then
        r = reach_of(x_of(v))*n_of(y_of(v))
        if (code == o_shift_left .and. n_of(y_of(v)) < 20) r = ishft(reach_of(x_of(v)), int(n_of(y_of(v))))
      end if
    end if
    if (abs(r) > 1000000) r = unknown
    reach(v) = r
  end subroutine find_reach

  subroutine check_memory(fits)                      ! the loads of later rounds now come before the stores
    logical, intent(out) :: fits
    integer :: v
    fits = .false.
    v = first_of(last)
    do while (v > 0)
      if (code_of(v) == o_store) then
        if (.not. is_separate(v, head)) return
        if (.not. is_separate(v, inner)) return
      end if
      v = next_of(v)
    end do
    fits = .true.
  end subroutine check_memory

  function is_separate(v, b) result(answer)          ! the store v from all loads in b
    integer, intent(in) :: v, b
    logical :: answer
    integer :: w
    answer = .false.
    w = first_of(b)
    do while (w > 0)
      if (code_of(w) == o_load) then
        if (.not. are_distinct((fact_of(v)), (fact_of(w)), head)) then
          if (.not. (never_changes(w) .or. is_next_place(v, w))) return
        end if
      end if
      w = next_of(w)
    end do
    answer = .true.
  end function is_separate

  function is_next_place(v, w) result(answer)        ! the load w of a later round is behind or in front of all that v has stored
    integer, intent(in) :: v, w
    logical :: answer
    integer(int64) :: step
    answer = .false.
    if (x_of(v) /= x_of(w) .or. n_of(v) /= n_of(w) .or. block_of(x_of(w)) == inner) return
    step = abs(reach_of(x_of(w)))
    answer = step >= max(type_bytes(type_of(v)), type_bytes(type_of(w))) .and. step < unknown
  end function is_next_place

  subroutine find_later_uses(needs_last)             ! of values of the loop behind it
    logical, intent(out) :: needs_last
    integer :: i, b, v, k
    integer :: blocks(3)
    blocks(1) = head
    blocks(2) = inner
    blocks(3) = last
    if (.not. are_counted) then
      call count_uses(uses)
      call grow(is_taken, known + 1)
      call grow(spread, known + 1)
      call grow(spread_in, known + 1)
      do i = 1, known
        is_taken(i) = 0
        spread_in(i) = 0
      end do
      are_counted = .true.
    end if
    do i = 1, 3
      b = blocks(i)
      v = first_of(b)
      do while (v > 0)
        call list_operands(v)
        do k = 1, listed_count
          uses(listed(k)) = uses(listed(k)) - 1
        end do
        v = next_of(v)
      end do
      if (end_value(b) > 0) uses(end_value(b)) = uses(end_value(b)) - 1
    end do
    needs_last = .false.
    do i = 1, 3
      v = first_of(blocks(i))
      do while (v > 0)
        if (uses(v) > 0) needs_last = .true.
        v = next_of(v)
      end do
    end do
  end subroutine find_later_uses

  ! ------ Lanes

  ! One for each round, if all real numbers in which they differ have the same type, stand next to each other in memory and no other
  ! operation needs them than one that takes whole registers
  subroutine find_lanes()
    integer :: type
    logical :: fits
    lanes = 1
    if (wide_name == 0 .or. .not. (has_avx2 .or. is_arm64)) return
    type = t_none
    call check_lanes(head, type, fits)
    if (fits) call check_lanes(inner, type, fits)
    if (fits) call check_lanes(last, type, fits)
    if (fits) call check_order(fits)
    if (.not. fits .or. type == t_none) return
    lanes = 32/type_bytes(type)
    if (is_arm64) lanes = lanes/2
  end subroutine find_lanes

  subroutine check_lanes(b, type, fits)
    integer, intent(in) :: b
    integer, intent(inout) :: type                   ! of the lanes
    logical, intent(out) :: fits
    integer :: v, k, code
    fits = .false.
    v = first_of(b)
    do while (v > 0)
      code = code_of(v)
      if (code == o_store) then
        if (.not. type_is_real(type_of(v))) return
      end if
      if (type_is_real(type_of(v)) .and. (same(v) == 0 .or. code == o_store)) then
        if (type == t_none) type = type_of(v)
        if (type /= type_of(v)) return
        if (code == o_load .or. code == o_store) then
          if (reach_of((x_of(v))) /= type_bytes(type)) return
        else if (code == c_phi) then
          if (b /= inner) return
        else if (code /= o_add .and. code /= o_subtract .and. code /= o_multiply .and. code /= o_divide .and. &
                 code /= o_negate .and. code /= o_square_root) then
          return
        end if
      else if (same(v) == 0) then
        if (code == o_load) return
        call list_operands(v)
        do k = 1, listed_count
          if (type_is_real(type_of(listed(k))) .and. same_number(listed(k)) == 0) return
        end do
      end if
      v = next_of(v)
    end do
    fits = .true.
  end subroutine check_lanes

  ! In the rest of the loop, an access of all lanes comes before the next access of the first one. That changes nothing if they meet
  ! nowhere or only in the same lane
  subroutine check_order(fits)
    logical, intent(out) :: fits
    integer :: v, w
    fits = .false.
    v = first_of(last)
    do while (v > 0)
      if (code_of(v) == o_store) then
        w = first_of(last)
        do while (w > 0)
          if (w /= v .and. (code_of(w) == o_load .or. code_of(w) == o_store)) then
            if (x_of(w) /= x_of(v) .or. n_of(w) /= n_of(v)) then
              if (.not. are_distinct((fact_of(v)), (fact_of(w)), head)) return
            end if
          end if
          w = next_of(w)
        end do
      end if
      v = next_of(v)
    end do
    fits = .true.
  end subroutine check_order

  ! ------ The number of copies

  ! As many as registers can hold, if the inner loop waits for its sums and not for the number of its operations
  subroutine choose_rounds(needs_last, rounds)
    logical, intent(in) :: needs_last
    integer, intent(out) :: rounds
    integer :: v, k, x, longest, operations, work, held, pipes, most_whole, most_real
    integer(int64) :: there
    rounds = 0
    longest = 0
    operations = 0
    work = 0
    held = 0
    sums = 0
    do k = 1, 4
      needed(k) = 0
    end do
    v = first_of(inner)
    do while (v > 0)
      call find_wait(v)
      if (code_of(v) == c_phi) then
        call take(v)
        if (type_is_real(type_of(v)) .and. same(v) == 0) sums = sums + 1
      else if (code_of(v) == o_load .or. type_is_real(type_of(v))) then
        operations = operations + 2
        if (same(v) == 0 .and. code_of(v) /= o_load) work = work + 1
        if (same(v) == 0 .and. code_of(v) == o_load .and. uses_within(v) > 1) held = held + 1
      else if (.not. is_constant(v)) then
        operations = operations + 1                  ! often a part of an address
      end if
      call list_operands(v)
      do k = 1, listed_count
        x = listed(k)
        if (code_of(v) == c_phi) exit
        if (block_of(x) /= inner .and. .not. is_constant(x)) call take(x)
      end do
      v = next_of(v)
    end do
    v = first_of(inner)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      x = from_round(v, inner)
      if (block_of(x) == inner .and. same(v) == 0) longest = max(longest, wait(x))
      v = next_of(v)
    end do
    if (plan(inner) == p_pairs) lanes = 1
    if (lanes == 1 .and. plan(inner) == p_new .and. 6*longest <= operations) return
    most_whole = 11
    most_real = 13
    if (is_arm64) then
      most_whole = 15
      most_real = 26
    end if
    pipes = 2
    if (is_arm64 .and. lanes > 1) pipes = 4          ! of most processors, for operations with lanes
    rounds = min(most_rounds, 1 + 2*pipes*longest/max(work, 1))
    if (rounds < most_rounds) rounds = min(rounds, 4)
    if (lanes > 1) then
      needed(1) = 0                                  ! each copy has the same places at another distance
      needed(3) = needed(3) + held
      needed(4) = needed(4) + 1
      if (plan(inner) == p_registers) rounds = min(rounds, 4)
      if (plan(inner) == p_register) rounds = 1
    else if (plan(inner) /= p_new) then
      rounds = min(rounds, plan(inner))
    end if
    do while (rounds > 1)
      if (needed(2) + rounds*needed(1) <= most_whole .and. needed(4) + rounds*needed(3) <= most_real .and. &
          rounds*in_loop <= most_copies) exit
      rounds = rounds - 1
      if (rounds > 4) rounds = 4
    end do
    if (rest > 0) then
      x = from_front(rest, last)
      if (.not. is_constant(x)) return
      there = n_of(x)
    else
      x = from_front(counter, last)
      if (.not. is_constant(x) .or. .not. is_constant(limit)) return
      there = n_of(limit) - n_of(x) + 1 - first_step
    end if
    if (needs_last) there = there - 1
    if (there < lanes) then
      lanes = 1
      if (6*longest <= operations) rounds = 0
    end if
    if (there < rounds*lanes) rounds = int(max(there, 0_int64))/lanes
  end subroutine choose_rounds

  function uses_within(v) result(count)              ! of a value of the inner loop, there
    integer, intent(in) :: v
    integer :: count, w, k
    count = 0
    w = next_of(v)
    do while (w > 0)
      call list_operands(w)
      do k = 1, listed_count
        if (listed(k) == v) count = count + 1
      end do
      w = next_of(w)
    end do
  end function uses_within

  subroutine join_products()                         ! with their sums, which now have others to fill their time
    integer :: v
    v = first_of(inner)
    do while (v > 0)
      if (code_of(v) == o_multiply .and. a_of(v) == is_waiting) then
        n_of(v) = 0
        a_of(v) = 0
      end if
      v = next_of(v)
    end do
  end subroutine join_products

  subroutine take(v)                                 ! the register of v is needed all the time
    integer, intent(in) :: v
    integer :: k
    if (is_taken(v) == inner) return
    is_taken(v) = inner
    k = 1 + same_number(v)
    if (type_is_real(type_of(v))) k = k + 2
    needed(k) = needed(k) + 1
  end subroutine take

  subroutine find_wait(v)
    integer, intent(in) :: v
    integer :: k, x
    wait(v) = -1
    if (same(v) == 1) return
    if (code_of(v) == c_phi) then
      wait(v) = 0
      x = from_round(v, inner)                       ! a counter is never waited for
      if (.not. type_is_real(type_of(v)) .and. code_of(x) == o_add) then
        if (x_of(x) == v .and. same_number(y_of(x)) == 1) wait(v) = -1
        if (y_of(x) == v .and. same_number(x_of(x)) == 1) wait(v) = -1
      end if
      return
    end if
    call list_operands(v)
    do k = 1, listed_count
      if (block_of(listed(k)) == inner) wait(v) = max(wait(v), wait(listed(k)))
    end do
    if (wait(v) < 0) return
    k = 1
    if (code_of(v) == o_load .or. code_of(v) == o_multiply) k = 4
    if (type_is_real(type_of(v))) then
      if (code_of(v) == o_add .or. code_of(v) == o_subtract) k = 4
      if (code_of(v) == o_divide .or. code_of(v) == o_square_root) k = 12
    end if
    wait(v) = wait(v) + k
  end subroutine find_wait

  !
  !   front:   enough rounds?                      otherwise head
  !   top, middle, bottom:  the new loop, as head, inner and last
  !   behind:  are there rounds left?              otherwise the exit of the loop
  !
  ! If something behind the loop uses its values, at least one round stays for the old one

  subroutine build(rounds, needs_last)
    integer, intent(in) :: rounds
    logical, intent(in) :: needs_last
    integer :: front, top, middle, bottom, behind, exit_block, v, k, count, type, least, left, next
    if (rounds*sums >= enough_sums) call join_products()
    front = front_of(head)
    exit_block = to_1(last)
    if (exit_block == head) exit_block = to_2(last)
    call new_blocks(head, 4, top)
    middle = top + 1
    bottom = top + 2
    behind = top + 3
    call make_plans()
    plan(middle) = p_finished
    plan(inner) = p_finished
    if (rounds > 4) plan(inner) = p_four
    if (lanes > 1) then
      wide_used = .true.
      plan(inner) = p_pairs
      if (rounds > 1) plan(inner) = p_register
      if (rounds > 4) plan(inner) = p_registers
    end if
    call grow(twin, (rounds + 1)*known + 1)
    least = rounds*lanes
    if (needs_last) least = least + 1
    call find_count(front, count)
    type = type_of(count)
    end_kind(front) = e_branch
    end_value(front) = compared(front, o_greater_equal, type, count, whole(front, type, int(least, int64)))
    to_1(front) = top
    to_2(front) = head
    call open_phis(top, front, rounds)
    left = new_phi(top, front, type, count)
    call write_steps(top, rounds)
    call write_copies(head, rounds, front, top, middle)
    end_kind(top) = e_jump
    to_1(top) = middle
    v = first_of(inner)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      do k = 0, rounds - 1
        if (k == 0 .or. same(v) == 0) then
          next = start_of(v, k, front, top, middle)
        end if
        twin(k*known + v) = next
      end do
      v = next_of(v)
    end do
    call write_copies(inner, rounds, front, top, middle)
    v = first_of(inner)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      do k = 0, rounds - 1
        if (k > 0 .and. same(v) == 1) exit
        next = from_round(v, inner)
        if (is_in_lanes(v)) then
          next = in_all_lanes(next, k, front, top, middle)
        else
          next = twin_of(next, k)
        end if
        call close_phi((twin(k*known + v)), middle, next)
      end do
      v = next_of(v)
    end do
    end_kind(middle) = e_branch
    end_value(middle) = twin_of((end_value(inner)), 0)
    to_1(middle) = middle
    to_2(middle) = bottom
    if (to_1(inner) /= inner) then
      to_1(middle) = bottom
      to_2(middle) = middle
    end if
    call write_rest(rounds, front, top, middle)
    v = first_of(head)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      call find_next(v, bottom, rounds)
      call close_phi((twin(v)), bottom, (twin(rounds*known + v)))
      v = next_of(v)
    end do
    next = made(bottom, o_add, type, left, whole(bottom, type, int(-rounds*lanes, int64)))
    call close_phi(left, bottom, next)
    end_kind(bottom) = e_branch
    end_value(bottom) = compared(bottom, o_greater_equal, type, next, whole(bottom, type, int(least, int64)))
    to_1(bottom) = top
    to_2(bottom) = behind
    if (lanes > 1) v = made(behind, c_quiet, t_i32, 0, 0)
    end_kind(behind) = e_jump
    to_1(behind) = head
    if (.not. needs_last) then
      end_kind(behind) = e_branch
      end_value(behind) = compared(behind, o_equal, type, next, whole(behind, type, 0_int64))
      to_1(behind) = exit_block
      to_2(behind) = head
      call add_from(exit_block, last, behind)
    end if
    v = first_of(head)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      call add_operand(v, (twin(rounds*known + v)), behind)
      v = next_of(v)
    end do
  end subroutine build

  function start_of(v, k, front, top, middle) result(w)        ! the phi v of the inner loop in copy k
    integer, intent(in) :: v, k, front, top, middle
    integer :: w, x
    x = from_front(v, inner)
    if (is_in_lanes(v)) then
      w = new_phi(middle, top, (type_of(v)), in_all_lanes(x, k, front, top, middle))
      lanes_of(w) = lanes
    else
      w = new_phi(middle, top, (type_of(v)), twin_of(x, k))
    end if
    fact_of(w) = fact_in_front((fact_of(v)))
  end function start_of

  subroutine find_next(v, bottom, rounds)            ! what the phi v of the outer loop is after all copies
    integer, intent(in) :: v, bottom, rounds
    integer :: step, next
    step = step_of(v)
    next = twin_of((from_round(v, last)), rounds - 1)
    if (step > 0 .and. lanes > 1) then
      next = made(bottom, o_add, (type_of(v)), (twin((rounds - 1)*known + v)), step_of_copy(bottom, step))
    end if
    twin(rounds*known + v) = next
  end subroutine find_next

  function step_of_copy(b, step) result(w)
    integer, intent(in) :: b, step
    integer :: w
    if (is_constant(step)) then
      w = whole(b, (type_of(step)), n_of(step)*lanes)
    else if (lanes > 1) then
      w = made(b, o_multiply, (type_of(step)), step, whole(b, (type_of(step)), int(lanes, int64)))
    else
      w = step
    end if
  end function step_of_copy

  function is_in_lanes(v) result(answer)             ! a value of the loop
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (lanes == 1) return
    answer = code_of(v) == o_store
    if (.not. answer .and. same(v) == 0) answer = type_is_real(type_of(v))
  end function is_in_lanes

  ! The real number v of copy k. What all rounds share is spread over the lanes once, where it is made or in front of the loop
  function in_all_lanes(v, k, front, top, middle) result(w)
    integer, intent(in) :: v, k, front, top, middle
    integer :: w, b
    if (is_within(v)) then
      if (same(v) == 0) then
        w = twin(k*known + v)
        return
      end if
    end if
    if (spread_in(v) /= head) then
      b = front
      if (is_within(v)) then
        b = top
        if (block_of(v) == inner) b = middle
        if (block_of(v) == last) b = middle + 1
      end if
      w = made(b, c_splat, (type_of(v)), twin_of(v, k), 0)
      lanes_of(w) = lanes
      spread(v) = w
      spread_in(v) = head
    end if
    w = spread(v)
  end function in_all_lanes

  subroutine find_count(front, count)                ! of the rounds, at least 1 or meaningless and not greater than 0
    integer, intent(in) :: front
    integer, intent(out) :: count
    integer :: x, y
    if (rest > 0) then
      count = from_front(rest, last)
      return
    end if
    x = known_in(front, limit)
    y = from_front(counter, last)
    if (type_bytes(type_of(counter)) == 4) then
      x = long(front, x)
      y = long(front, y)
    end if
    count = made(front, o_subtract, t_i64, x, y)
    if (first_step /= 1) count = made(front, o_add, t_i64, count, whole(front, t_i64, 1 - first_step))
  end subroutine find_count

  function known_in(b, v) result(w)                  ! a value that is_outside also is a constant of the loop
    integer, intent(in) :: b, v
    integer :: w
    w = v
    if (is_constant(v)) w = whole(b, (type_of(v)), (n_of(v)))
  end function known_in

  subroutine open_phis(top, front, rounds)
    integer, intent(in) :: top, front, rounds
    integer :: v, w, k
    v = first_of(head)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      w = new_phi(top, front, (type_of(v)), (from_front(v, last)))
      fact_of(w) = fact_in_front((fact_of(v)))
      do k = 0, rounds - 1
        twin(k*known + v) = w
      end do
      v = next_of(v)
    end do
  end subroutine open_phis

  subroutine write_steps(top, rounds)
    integer, intent(in) :: top, rounds
    integer :: v, w, k, step
    v = first_of(head)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      step = step_of(v)
      if (step > 0) then
        step = step_of_copy(top, step)
        w = twin(v)
        do k = 1, rounds - 1
          w = made(top, o_add, (type_of(v)), w, step)
          twin(k*known + v) = w
        end do
      end if
      v = next_of(v)
    end do
  end subroutine write_steps

  subroutine write_copies(from, rounds, front, top, middle)    ! equal operations of all rounds next to each other
    integer, intent(in) :: from, rounds, front, top, middle
    integer :: v, k, b
    b = top
    if (from == inner) b = middle
    v = first_of(from)
    do while (v > 0)
      if (code_of(v) /= c_phi) then
        do k = 0, rounds - 1
          if (k == 0 .or. same(v) == 0) then
            call write_copy(v, b, k, front, top, middle)
          else
            twin(k*known + v) = twin(v)
          end if
        end do
      end if
      v = next_of(v)
    end do
  end subroutine write_copies

  subroutine write_rest(rounds, front, top, middle)  ! one round after the other, each with what the one before has left
    integer, intent(in) :: rounds, front, top, middle
    integer :: v, k
    do k = 0, rounds - 1
      v = first_of(head)
      do while (v > 0 .and. k > 0)
        if (code_of(v) /= c_phi) exit
        if (step_of(v) == 0) twin(k*known + v) = twin_of((from_round(v, last)), k - 1)
        v = next_of(v)
      end do
      v = first_of(last)
      do while (v > 0)
        call write_copy(v, middle + 1, k, front, top, middle)
        v = next_of(v)
      end do
    end do
  end subroutine write_rest

  subroutine write_copy(v, b, k, front, top, middle)
    integer, intent(in) :: v, b, k, front, top, middle
    integer :: w
    if (is_in_lanes(v)) then
      call write_lanes(v, k, front, top, middle, w)
    else
      call write_single(v, k, w)
    end if
    a_of(w) = a_of(v)
    fact_of(w) = fact_in_front((fact_of(v)))
    call link_last(b, w)
    twin(k*known + v) = w
  end subroutine write_copy

  subroutine write_lanes(v, k, front, top, middle, w)
    integer, intent(in) :: v, k, front, top, middle
    integer, intent(out) :: w
    integer :: x, y, code, zero
    code = code_of(v)
    if (code == o_load .or. code == o_store) then
      x = twin_of((x_of(v)), k)
      y = 0
      if (code == o_store) y = in_all_lanes((y_of(v)), k, front, top, middle)
    else if (code == o_negate) then                  ! -0.0 - x
      code = o_subtract
      zero = whole(front, (type_of(v)), minus_zero(type_of(v)))
      x = made(front, c_splat, (type_of(v)), zero, 0)
      lanes_of(x) = lanes
      y = in_all_lanes((x_of(v)), k, front, top, middle)
    else
      x = in_all_lanes((x_of(v)), k, front, top, middle)
      y = 0
      if (y_of(v) > 0) y = in_all_lanes((y_of(v)), k, front, top, middle)
    end if
    w = make_value(code, (type_of(v)), x, y, (n_of(v)))
    lanes_of(w) = lanes
  end subroutine write_lanes

  subroutine write_single(v, k, w)
    integer, intent(in) :: v, k
    integer, intent(out) :: w
    integer :: i
    w = make_value((code_of(v)), (type_of(v)), (x_of(v)), (y_of(v)), (n_of(v)))
    do i = 1, places_in(w)
      call put_operand(w, i, twin_of(operand_at(v, i), k))
    end do
  end subroutine write_single

  function twin_of(v, k) result(w)
    integer, intent(in) :: v, k
    integer :: w
    w = v
    if (is_within(v)) w = twin(k*known + v)
  end function twin_of

  function fact_in_front(fact) result(f)             ! without scopes that begin in the loop: each round has others
    integer, intent(in) :: fact
    integer :: f
    f = fact
    do while (f > 0)
      if (fact_scope(f) /= s_nothing) then
        if (.not. is_in_loop((final_block((scope_start(fact_scope(f))))), head)) exit
      end if
      f = fact_outside(f)
    end do
  end function fact_in_front

end module side_by_side
