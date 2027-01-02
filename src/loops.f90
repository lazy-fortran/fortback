! Values that are the same in every round of a loop are calculated in front of it, and counters are kept with the width in which
! addresses need them.
module loops
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, t_f32, o_load, type_is_real, t_i32, t_i64, t_u64, o_constant, o_address, o_local, o_parameter, o_add, &
                o_subtract, o_and, o_divide, o_remainder, o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal, &
                o_convert, o_copy_memory, o_clear_memory, o_call, o_call_address, o_store, o_multiply
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, a_of, n_of, block_of, next_of, lanes_of, operand, &
                    operand_from, order, order_count, block_count, first_of, end_kind, end_value, end_type, to_1, to_2, &
                    has_list, new_block, new_operands, make_value, link_first, link_last, link_before, unlink, resolve, is_pure, &
                    is_constant, is_short, grow, c_phi, e_jump, e_branch, m_pure, c_rare, index_of, c_pair, c_splat, c_quiet, &
                    c_wide_call, wide_form, f_always, replace, final_value
  use operands, only: places_in, operand_at, put_operand
  use values, only: s_nothing, s_own, is_reached, fact_of, fact_object, fact_outside, fact_scope, scope_start, final_block, &
                    fact_base, fact_bytes, final_value, variable_offset, variable_bytes, scale_of
  use processor, only: has_avx2, is_arm64, inverts_divisors
  use memory, only: is_named, state_block, is_call
  use simplify, only: state_of
  use fixed_data, only: is_fixed, fixed_bytes
  use number_ranges, only: find_range, endless
  use edges, only: sequence, reached_count, before_first, before_count, before, loop_head, loop_before, dominates, successors, &
                   replace_successor, find_blocks_before, find_dominators, find_loops
  implicit none
  private
  public :: unroll_short_loops, open_single_rounds, open_loops, move_out_of_loops, move_lanes_out_of_loops, widen_counters, &
            front_of, is_in_loop, is_outside, &
            can_always_be_loaded, is_in_used_object

  integer, allocatable :: front(:)                   ! for the first block of a loop: the block in front, which leads only to it
  integer, allocatable :: outside(:)
  integer, allocatable :: wide_of(:)                 ! for a counter with 32 bits: the one with 64
  integer :: widened                                 ! values that wide_of knows
  integer, allocatable :: copy_of(:), later(:)       ! of the values of a loop in the present round and of its phis in the next one
  integer, allocatable :: is_number(:)               ! of the present loop once it is written out. 2: a number, 1: from tables
  integer, parameter :: most_rounds = 16, most_copies = 300
  integer, parameter :: most_with_branches = 8       ! rounds of a loop with several blocks
  integer, parameter :: body_for_table = 12          ! the same for each number that such a function takes from a table
  integer, parameter :: body_of_function = 35        ! operations of a function in place of its call, which counts as one
  integer, allocatable :: parts(:)                   ! its blocks, the first one is its head
  integer, allocatable :: part_copy(:)               ! of a block of the loop in the present round
  integer :: part_count

contains

  function front_of(h) result(b)
    integer, intent(in) :: h
    integer :: b
    b = front(h)
  end function front_of

  function is_in_loop(b, h) result(answer)           ! h: first block of a loop
    integer, intent(in) :: b, h
    logical :: answer
    integer :: k
    answer = .true.
    k = loop_head(b)
    do while (k > 0)
      if (k == h) return
      k = loop_before(k)
    end do
    answer = .false.
  end function is_in_loop

  ! Gives each loop a block in front, with the edges known afterwards
  subroutine open_loops()
    integer :: i, h, count
    logical :: is_changed
    call find_loops()
    is_changed = .false.
    count = reached_count
    do i = 1, count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      call make_front(h, is_changed)
    end do
    if (is_changed) then
      call find_blocks_before()
      call find_dominators()
      call find_loops()
    end if
    call grow(front, size(loop_head))
    do i = 1, reached_count
      h = sequence(i)
      if (loop_head(h) == h) front(h) = the_front(h)
    end do
  end subroutine open_loops

  function the_front(h) result(b)
    integer, intent(in) :: h
    integer :: b, k
    b = 0
    do k = before_first(h), before_first(h) + before_count(h) - 1
      if (.not. dominates(h, before(k))) b = before(k)
    end do
  end function the_front

  subroutine make_front(h, is_changed)
    integer, intent(in) :: h
    logical, intent(inout) :: is_changed
    integer :: k, count, p, new, v, w, x, first, stay, i, place
    count = 0
    do k = before_first(h), before_first(h) + before_count(h) - 1
      p = before(k)
      if (dominates(h, p)) cycle
      count = count + 1
      call grow(outside, count)
      outside(count) = p
    end do
    if (count == 1) then
      if (successors(outside(1)) == 1) return
    end if
    is_changed = .true.
    new = new_block()
    end_kind(new) = e_jump
    to_1(new) = h
    do k = 1, count
      call replace_successor((outside(k)), h, new)
    end do
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      first = new_operands(count + y_of(v))          ! those from outside for a phi in the new block, the others stay
      w = make_value(c_phi, type_of(v), first, 0, 0_int64)
      lanes_of(w) = lanes_of(v)
      stay = first + count
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (dominates(h, operand_from(k))) then
          operand(stay) = operand(k)
          operand_from(stay) = operand_from(k)
          stay = stay + 1
        else
          operand(first + y_of(w)) = operand(k)
          operand_from(first + y_of(w)) = operand_from(k)
          y_of(w) = y_of(w) + 1
        end if
      end do
      x = w
      if (y_of(w) == 1) x = operand(first)
      if (y_of(w) > 1) call link_last(new, w)
      operand(stay) = x
      operand_from(stay) = new
      x_of(v) = first + count
      y_of(v) = stay - first - count + 1
      v = next_of(v)
    end do
    place = 0
    do i = 1, order_count
      if (order(i) == h) place = i
    end do
    order_count = order_count + 1
    call grow(order, order_count)
    do i = order_count, place + 1, -1
      order(i) = order(i - 1)
    end do
    order(place) = new
  end subroutine make_front

  ! ------ Loops of few rounds, one round behind the other

  subroutine unroll_short_loops(is_changed)
    logical, intent(out) :: is_changed
    integer :: i, h, rounds, count
    is_changed = .false.
    call open_loops()
    count = reached_count
    do i = 1, count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (front(h) == 0) cycle
      if (end_kind(h) /= e_branch .or. to_1(h) /= h .and. to_2(h) /= h) then
        call unroll_blocks(h, is_changed)
        cycle
      end if
      call count_rounds(h, h, rounds)
      if (rounds == 0) cycle
      if (rounds*length_of(h) > most_copies) cycle
      if (fills_lanes(h, rounds)) cycle
      call unroll(h, rounds)
      is_changed = .true.
    end do
  end subroutine unroll_short_loops

  subroutine open_single_rounds(is_changed)          ! of loops with lanes: what does all in one round is no loop
    logical, intent(out) :: is_changed
    integer :: i, h, rounds
    is_changed = .false.
    call open_loops()
    do i = 1, reached_count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (front(h) == 0) cycle
      if (end_kind(h) /= e_branch .or. to_1(h) /= h .and. to_2(h) /= h) cycle
      call count_rounds(h, h, rounds)
      if (rounds /= 1) cycle
      call unroll(h, 1)
      is_changed = .true.
    end do
  end subroutine open_single_rounds

  ! The numbers of an elementary function in block b fill whole registers, so that vector_loops makes a round or a few out of the loop
  function fills_lanes(b, rounds) result(answer)
    integer, intent(in) :: b, rounds
    logical :: answer
    integer :: v
    logical :: is_function
    answer = .false.
    if (.not. (has_avx2 .or. is_arm64)) return
    v = first_of(b)
    do while (v > 0)
      is_function = code_of(v) == c_rare
      if (code_of(v) == o_call) is_function = wide_form(a_of(v), f_always) > 0         ! its operations follow later, see expand_calls
      if (is_function .and. type_of(v) == t_f32) answer = mod(rounds, 8) == 0
      if (is_function .and. type_of(v) /= t_f32) answer = mod(rounds, 4) == 0
      if (answer) return
      v = next_of(v)
    end do
  end function fills_lanes

  ! The operations of a round that are left when the counter is a number: not those with it and with numbers alone. What follows
  ! from entries of tables and what stands outside counts half, because tables hold the same few numbers again and again
  function length_of(h) result(length)
    integer, intent(in) :: h
    integer :: length, v, halves
    halves = 0
    call grow(is_number, values_count + 1)
    v = first_of(h)
    do while (v > 0)
      is_number(v) = 0
      if (becomes_number(v, h)) then
        is_number(v) = 2
      else if (code_of(v) /= o_constant .and. code_of(v) /= c_phi) then
        if ((is_pure(code_of(v)) .or. code_of(v) == o_load) .and. follows_from_tables(v, h)) is_number(v) = 1
        if (.not. is_distance(v, h)) halves = halves + 2 - is_number(v)
        if (code_of(v) == c_rare) halves = halves - 2*body_of_function
        if (is_in_known_table(v)) halves = halves - 2*body_for_table
      end if
      v = next_of(v)
    end do
    length = max(1, (halves + 1)/2)
  end function length_of

  function follows_from_tables(v, h) result(answer)
    integer, intent(in) :: v, h
    logical :: answer
    answer = is_repeated(x_of(v), h) .and. is_repeated(y_of(v), h) .and. is_repeated(z_of(v), h)
  end function follows_from_tables

  function is_repeated(x, h) result(answer)
    integer, intent(in) :: x, h
    logical :: answer
    answer = x == 0
    if (answer) return
    answer = is_constant(x) .or. block_of(x) /= h
    if (.not. answer) answer = is_number(x) >= 1
  end function is_repeated

  function is_distance(v, h) result(answer)          ! an address + number, which a load or store takes into its own distance
    integer, intent(in) :: v, h
    logical :: answer
    answer = code_of(v) == o_add .and. type_of(v) == t_u64
    if (answer) answer = is_known(x_of(v), h) .or. is_known(y_of(v), h)
  end function is_distance

  function becomes_number(v, h) result(answer)       ! the values of the loop h in front of v are known
    integer, intent(in) :: v, h
    logical :: answer
    integer :: i
    answer = code_of(v) == o_constant .or. code_of(v) == o_address
    if (answer) return
    if (code_of(v) == c_phi) then
      do i = x_of(v), x_of(v) + y_of(v) - 1
        if (block_of(operand(i)) == h) then
          answer = is_step(operand(i), v)
          if (.not. answer) return
        else if (.not. is_constant(operand(i))) then
          answer = .false.
          return
        end if
      end do
    else if (code_of(v) == o_load) then
      answer = is_known(x_of(v), h)
      if (answer) answer = is_from_table(x_of(v))
    else if (is_pure(code_of(v)) .and. x_of(v) > 0) then
      answer = is_known(x_of(v), h) .and. is_known(y_of(v), h) .and. is_known(z_of(v), h)
    end if
  end function becomes_number

  function is_step(next, i) result(answer)           ! next = i + number
    integer, intent(in) :: next, i
    logical :: answer
    answer = code_of(next) == o_add
    if (answer) answer = x_of(next) == i .and. is_constant(y_of(next))
  end function is_step

  function is_known(x, h) result(answer)             ! x = 0: there is no such operand
    integer, intent(in) :: x, h
    logical :: answer
    answer = x == 0
    if (answer) return
    answer = is_constant(x) .or. code_of(x) == o_address
    if (.not. answer .and. block_of(x) == h) answer = is_number(x) == 2
  end function is_known

  recursive function is_from_table(x) result(answer) ! an address in data that no program changes
    integer, intent(in) :: x
    logical :: answer
    answer = .false.
    if (code_of(x) == o_address) answer = is_fixed((a_of(x)))
    if (code_of(x) == o_add) then
      answer = is_from_table(x_of(x))
      if (.not. answer) answer = is_from_table(y_of(x))
    end if
  end function is_from_table

  subroutine count_rounds(h, last, rounds)           ! last: the block that goes back to h. 0: not known or too many
    integer, intent(in) :: h, last
    integer, intent(out) :: rounds
    integer :: v, x, i, k, start, next
    integer(int64) :: now, step, limit
    logical :: goes_on, tests_next
    rounds = 0
    v = end_value(last)
    if (code_of(v) < o_equal .or. code_of(v) > o_greater_equal) return
    if (a_of(v) /= t_i32 .and. a_of(v) /= t_i64) return
    if (.not. is_constant(y_of(v))) return
    limit = n_of(y_of(v))
    x = x_of(v)
    tests_next = code_of(x) == o_add
    i = x
    if (tests_next) i = x_of(x)
    if (code_of(i) /= c_phi) return
    if (block_of(i) /= h .or. y_of(i) /= 2) return
    k = x_of(i)
    if (operand_from(k) /= front(h)) k = k + 1
    if (operand_from(k) /= front(h)) return
    start = operand(k)
    next = operand(2*x_of(i) + 1 - k)
    if (.not. is_constant(start) .or. code_of(next) /= o_add) return
    if (tests_next .and. next /= x) return
    if (x_of(next) /= i .or. .not. is_constant(y_of(next))) return
    now = n_of(start)
    step = n_of(y_of(next))
    if (.not. is_short(now) .or. .not. is_short(step) .or. .not. is_short(limit)) return
    do k = 1, most_rounds
      if (tests_next) now = now + step
      if (.not. is_short(now)) return
      select case (code_of(v))
      case (o_equal)
        goes_on = now == limit
      case (o_not_equal)
        goes_on = now /= limit
      case (o_less)
        goes_on = now < limit
      case (o_less_equal)
        goes_on = now <= limit
      case (o_greater)
        goes_on = now > limit
      case default
        goes_on = now >= limit
      end select
      if (to_1(last) /= h) goes_on = .not. goes_on
      if (.not. goes_on) then
        rounds = k
        return
      end if
      if (.not. tests_next) now = now + step
    end do
  end subroutine count_rounds

  function in_round(x, h) result(y)                  ! the value x of the loop in the present round
    integer, intent(in) :: x, h
    integer :: y
    y = x
    if (x == 0) return
    if (is_part(block_of(x), h)) y = copy_of(x)
  end function in_round

  function is_part(b, h) result(answer)              ! b can be newer than the loops
    integer, intent(in) :: b, h
    logical :: answer
    answer = b == h
    if (answer .or. b == 0 .or. b > size(loop_head)) return
    answer = loop_head(b) == h
  end function is_part

  ! The same for a loop with branches: it has no loop inside and is left only at its end
  subroutine unroll_blocks(h, is_changed)
    integer, intent(in) :: h
    logical, intent(inout) :: is_changed
    integer :: i, b, last, rounds, length, round, v, w, k, from, next, place, x
    call find_parts(h, last)
    if (last == 0) return
    call count_rounds(h, last, rounds)
    if (rounds == 0 .or. rounds > most_with_branches) return
    length = 0
    do i = 1, part_count
      length = length + length_of((parts(i)))
      if (rounds*length > most_copies) return
      if (fills_lanes((parts(i)), rounds)) return
    end do
    is_changed = .true.
    call grow(copy_of, values_count + 1)
    call grow(later, values_count + 1)
    do i = 1, part_count
      call forget_scopes((parts(i)), h)
    end do
    place = 0
    do i = 1, order_count
      if (order(i) == h) place = i
    end do
    k = (rounds - 1)*part_count
    order_count = order_count + k
    call grow(order, order_count)
    do i = order_count, place + k, -1
      order(i) = order(i - k)
    end do
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      k = x_of(v)
      if (operand_from(k) /= front(h)) k = k + 1
      copy_of(v) = operand(k)
      v = next_of(v)
    end do
    from = front(h)
    do round = 1, rounds - 1
      do i = 1, part_count
        b = new_block()
        call grow(part_copy, block_count)
        part_copy(parts(i)) = b
        order(place) = b
        place = place + 1
      end do
      call replace_successor(from, h, (part_copy(h)))
      do i = 1, part_count                           ! first the values: a phi can use one of a later block
        call copy_values((parts(i)), h)
      end do
      do i = 1, part_count
        call copy_phis((parts(i)), h)
        b = part_copy(parts(i))
        end_kind(b) = end_kind(parts(i))
        x = in_round((end_value(parts(i))), h)
        end_value(b) = x
        end_type(b) = end_type(parts(i))
        to_1(b) = part_copy_of((to_1(parts(i))), h)
        to_2(b) = part_copy_of((to_2(parts(i))), h)
      end do
      from = part_copy(last)
      end_kind(from) = e_jump
      end_value(from) = 0
      to_1(from) = h                                 ! until there is another round
      to_2(from) = 0
      v = first_of(h)
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        k = x_of(v)
        if (operand_from(k) == front(h)) k = k + 1
        later(v) = in_round((operand(k)), h)
        v = next_of(v)
      end do
      v = first_of(h)
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        copy_of(v) = later(v)
        v = next_of(v)
      end do
    end do
    v = first_of(h)
    do while (v > 0)
      next = next_of(v)
      if (code_of(v) /= c_phi) exit
      w = copy_of(v)
      call replace(v, w)
      v = next
    end do
    if (to_1(last) == h) to_1(last) = to_2(last)
    to_2(last) = 0
    end_kind(last) = e_jump
    end_value(last) = 0
  end subroutine unroll_blocks

  subroutine find_parts(h, last)                     ! last = 0: the loop has another form
    integer, intent(in) :: h
    integer, intent(out) :: last
    integer :: i, b
    last = 0
    part_count = 0
    do i = 1, reached_count
      b = sequence(i)
      if (part_count == 0 .and. b /= h) then         ! the head comes first, and is_in_loop takes long in deep loops
        if (loop_head(b) == h) return
        cycle
      end if
      if (.not. is_in_loop(b, h)) cycle
      if (loop_head(b) /= h) return
      part_count = part_count + 1
      call grow(parts, part_count)
      parts(part_count) = b
      if (part_count > most_copies) return
    end do
    do i = 1, part_count
      b = parts(i)
      if (end_kind(b) /= e_jump .and. end_kind(b) /= e_branch) return
      if (to_1(b) == h .or. end_kind(b) == e_branch .and. to_2(b) == h) then
        if (last > 0 .or. end_kind(b) /= e_branch) then
          last = 0
          return
        end if
        last = b
      end if
    end do
    do i = 1, part_count
      b = parts(i)
      if (b == last) cycle
      if (.not. is_part(to_1(b), h)) last = 0
      if (last == 0) return
      if (end_kind(b) == e_jump) cycle
      if (.not. is_part(to_2(b), h)) last = 0
      if (last == 0) return
    end do
    if (is_part(to_1(last), h) .and. is_part(to_2(last), h)) last = 0
  end subroutine find_parts

  function part_copy_of(b, h) result(c)
    integer, intent(in) :: b, h
    integer :: c
    c = b
    if (b == 0) return
    if (is_part(b, h)) c = part_copy(b)
  end function part_copy_of

  subroutine copy_values(b, h)                       ! phis get their operands later
    integer, intent(in) :: b, h
    integer :: v, w, k
    v = first_of(b)
    do while (v > 0)
      if (code_of(v) /= c_phi) then
        w = copied(v, h)
        call link_last((part_copy(b)), w)
        copy_of(v) = w
      else if (b /= h) then
        k = new_operands((y_of(v)))
        w = make_value(c_phi, (type_of(v)), k, (y_of(v)), 0_int64)
        fact_of(w) = fact_of(v)
        call link_last((part_copy(b)), w)
        copy_of(v) = w
      end if
      v = next_of(v)
    end do
  end subroutine copy_values

  subroutine copy_phis(b, h)
    integer, intent(in) :: b, h
    integer :: v, k, x
    if (b == h) return
    v = first_of(b)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      do k = 0, y_of(v) - 1
        x = in_round((operand(x_of(v) + k)), h)
        operand(x_of(copy_of(v)) + k) = x
        operand_from(x_of(copy_of(v)) + k) = part_copy(operand_from(x_of(v) + k))
      end do
      v = next_of(v)
    end do
  end subroutine copy_phis

  subroutine unroll(h, rounds)                       ! the last round stays where the loop was, the others stand in front
    integer, intent(in) :: h, rounds
    integer :: v, w, k, round, next, from
    call grow(copy_of, values_count + 1)
    call grow(later, values_count + 1)
    call forget_scopes(h, h)
    from = front(h)
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      k = x_of(v)
      if (operand_from(k) /= from) k = k + 1
      copy_of(v) = operand(k)
      v = next_of(v)
    end do
    do round = 1, rounds - 1
      v = first_of(h)
      do while (v > 0)
        if (code_of(v) /= c_phi) then
          w = copied(v, h)
          call link_last(from, w)
          copy_of(v) = w
        end if
        v = next_of(v)
      end do
      v = first_of(h)
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        k = x_of(v)
        if (operand_from(k) == from) k = k + 1
        later(v) = in_round((operand(k)), h)
        v = next_of(v)
      end do
      v = first_of(h)
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        copy_of(v) = later(v)
        v = next_of(v)
      end do
    end do
    v = first_of(h)
    do while (v > 0)
      next = next_of(v)
      if (code_of(v) /= c_phi) exit
      call replace(v, (copy_of(v)))
      v = next
    end do
    if (to_1(h) == h) to_1(h) = to_2(h)
    end_kind(h) = e_jump
    end_value(h) = 0
  end subroutine unroll

  function copied(v, h) result(w)
    integer, intent(in) :: v, h
    integer :: w, k, first
    first = x_of(v)
    if (has_list(code_of(v))) first = new_operands((y_of(v)))
    w = make_value(code_of(v), type_of(v), first, y_of(v), n_of(v))
    do k = 1, places_in(v)
      call put_operand(w, k, in_round((operand_at(v, k)), h))
    end do
    a_of(w) = a_of(v)
    fact_of(w) = fact_of(v)
  end function copied

  subroutine forget_scopes(b, h)                     ! those that began in the loop h: each round has others
    integer, intent(in) :: b, h
    integer :: v
    v = first_of(b)
    do while (v > 0)
      fact_of(v) = fact_behind((fact_of(v)), h)
      if (code_of(v) == o_copy_memory) a_of(v) = fact_behind((a_of(v)), h)
      v = next_of(v)
    end do
  end subroutine forget_scopes

  function fact_behind(fact, h) result(f)
    integer, intent(in) :: fact, h
    integer :: f
    f = fact
    do while (f > 0)
      if (fact_scope(f) /= s_nothing) then
        if (.not. is_part(final_block((scope_start(fact_scope(f)))), h)) exit
      end if
      f = fact_outside(f)
    end do
  end function fact_behind

  ! ------ In front of the loop

  subroutine move_out_of_loops(is_early)             ! in front of make_vectors. Its loads have no state_of, and c_quiet empties registers
    logical, intent(in) :: is_early
    integer :: i, b, v, next, h, target, found
    logical :: is_load, stays
    do i = 1, reached_count
      b = sequence(i)
      if (loop_head(b) == 0) cycle
      v = first_of(b)
      do while (v > 0)
        next = next_of(v)
        call resolve(v)
        if (inverts_divisors .and. code_of(v) == o_divide) then
          call take_inverse(v, (loop_head(b)))
          if (code_of(v) == o_multiply) v = y_of(v)
        end if
        is_load = code_of(v) == o_load
        stays = .not. is_early .and. is_load
        if (.not. is_early .and. lanes_of(v) > 0) then
          stays = is_load .or. type_bytes(type_of(v))*lanes_of(v) > 16
          if (.not. (has_avx2 .or. is_arm64)) stays = .true.         ! behind the question for the processor
        end if
        if (.not. stays) stays = .not. (is_load .or. is_worth_it(v) .or. is_pure_call(v) .or. is_part_of_question(v))
        if (.not. stays) then
          target = 0
          h = loop_head(b)
          do while (h > 0)
            if (front(h) == 0) exit
            if (code_of(v) == o_call) then           ! too expensive for a branch that may never run
              if (.not. has_same_operands(v, h) .or. .not. runs_always(b, h)) exit
            else if (.not. is_same_in(v, h)) then
              exit
            end if
            if (is_load) then                        ! no operation of the loop writes there, and a loop without rounds is no loop
              found = final_block((state_block(state_of(v))))
              if (.not. is_reached(found)) exit      ! an empty block that is gone. It may have been one of the loop
              if (is_in_loop(found, h)) exit
              if (b /= h) then
                if (.not. can_always_be_loaded(v, (front(h)))) then
                  if (.not. is_reached_first(v, b, h)) exit
                end if
              end if
            end if
            target = front(h)
            h = loop_before(h)
          end do
          if (target > 0) then
            call unlink(v)
            call link_last(target, v)
          end if
        end if
        v = next
      end do
    end do
  end subroutine move_out_of_loops

  ! Values with lanes that bundles.f90 has made from others that stay the same in a loop. Those with 32 bytes only if no operation of
  ! the loop empties the upper halves of the registers. At most so many for each loop, because each needs a register
  subroutine move_lanes_out_of_loops()
    integer :: i, b, v, next, h, moved, most
    logical :: stays
    most = 10
    if (is_arm64) most = 18
    do i = 1, reached_count
      b = sequence(i)
      h = loop_head(b)
      if (h == 0) cycle
      if (front(h) == 0 .or. .not. runs_always(b, h)) cycle
      moved = 0
      v = first_of(b)
      do while (v > 0)
        next = next_of(v)
        call resolve(v)
        if (code_of(v) == c_pair .or. code_of(v) == c_splat) then
          if (is_same_in(v, h) .and. moved < most) then
            stays = lanes_of(v) == 2
            if (.not. stays) stays = .not. empties_halves(h)
            if (stays) then
              call unlink(v)
              call link_last((front(h)), v)
              moved = moved + 1
            end if
          end if
        end if
        v = next
      end do
    end do
  end subroutine move_lanes_out_of_loops

  function empties_halves(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: i, v
    answer = .true.
    do i = 1, reached_count
      if (.not. is_in_loop((sequence(i)), h)) cycle
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == c_quiet .or. code_of(v) == o_call .or. code_of(v) == o_call_address .or. code_of(v) == c_wide_call) return
        if (code_of(v) == o_copy_memory .or. code_of(v) == o_clear_memory) return
        v = next_of(v)
      end do
    end do
    answer = .false.
  end function empties_halves

  ! x/y becomes x*(1/y), if y stays the same in the loop, and x does not
  subroutine take_inverse(v, h)
    integer, intent(in) :: v, h
    integer :: one, w
    if (.not. type_is_real(type_of(v)) .or. lanes_of(v) > 0) return
    if (front(h) == 0 .or. .not. is_outside((y_of(v)), h) .or. is_outside((x_of(v)), h)) return
    one = make_value(o_constant, (type_of(v)), 0, 0, ishft(1023_int64, 52))
    if (type_of(v) == t_f32) n_of(one) = 1065353216
    call link_before(one, v)
    w = make_value(o_divide, (type_of(v)), one, (y_of(v)), 0_int64)
    call link_before(w, v)
    code_of(v) = o_multiply
    y_of(v) = w
  end subroutine take_inverse

  function is_in_known_table(v) result(answer)       ! a load from a table of a function. It has all places that are asked for
    integer, intent(in) :: v
    logical :: answer
    integer :: f
    answer = .false.
    if (code_of(v) /= o_load) return
    f = fact_of(v)
    do while (f > 0 .and. .not. answer)
      answer = fact_object(f) == 3 .and. fact_bytes(f) > 0
      f = fact_outside(f)
    end do
  end function is_in_known_table

  ! v lies within its variable, also in a round in which the program does not get there and the index can be too large. The size of a
  ! variable of another file is unknown, so that only places near its beginning count
  function is_in_variable(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer(int64), parameter :: near = 4096, far = 1099511627776_int64
    integer(int64) :: low, high, at, bytes
    integer :: x
    x = x_of(v)
    answer = .false.
    if (.not. is_named(x)) return
    at = n_of(x) + n_of(v)
    if (code_of(x) == o_local) then
      at = at - variable_offset(a_of(x))
      bytes = variable_bytes(a_of(x))
    else
      bytes = fixed_bytes((a_of(x)))
      if (bytes == 0 .and. index_of(v) == 0) bytes = near
    end if
    low = 0
    high = 0
    if (index_of(v) > 0) call find_index_range((index_of(v)), 4, low, high)
    if (low < -far .or. high > far) return
    answer = at + low*scale_of(v) >= 0 .and. at + high*scale_of(v) + type_bytes(type_of(v)) <= bytes
  end function is_in_variable

  recursive subroutine find_index_range(i, depth, low, high)            ! also of a counter
    integer, intent(in) :: i, depth
    integer(int64), intent(out) :: low, high
    integer(int64) :: n
    call find_range(i, 4, low, high)
    if (depth == 0 .or. lanes_of(i) > 0) return
    if (code_of(i) == c_phi) call find_counter_range(i, low, high)
    if (code_of(i) == o_convert .and. (a_of(i) == t_i32 .or. a_of(i) == t_i64) .and. type_bytes(type_of(i)) == 8) &
      call find_index_range((x_of(i)), depth - 1, low, high)
    if (code_of(i) /= o_add) return
    if (.not. is_constant(y_of(i))) return
    n = n_of(y_of(i))
    if (.not. is_short(n)) return
    call find_index_range((x_of(i)), depth - 1, low, high)
    if (low > -endless) low = low + n
    if (high < endless) high = high + n
  end subroutine find_index_range

  ! From the start and the limit of the loop, if the counter grows from one number to another
  subroutine find_counter_range(i, low, high)
    integer, intent(in) :: i
    integer(int64), intent(inout) :: low, high
    integer :: k, next, last, test
    integer(int64) :: start, step, limit
    if (y_of(i) /= 2) return
    k = x_of(i)
    if (.not. is_constant(operand(k))) k = k + 1
    if (.not. is_constant(operand(k))) return
    start = n_of(operand(k))
    k = 2*x_of(i) + 1 - k
    next = final_value(operand(k))
    last = operand_from(k)
    if (code_of(next) /= o_add) return
    if (x_of(next) /= i .or. .not. is_constant(y_of(next)) .or. end_kind(last) /= e_branch) return
    step = n_of(y_of(next))
    test = final_value(end_value(last))
    if (step < 1 .or. to_1(last) /= block_of(i) .or. to_2(last) == to_1(last)) return
    if (code_of(test) /= o_less .and. code_of(test) /= o_less_equal .and. (code_of(test) /= o_not_equal .or. step > 1)) return
    if (a_of(test) /= t_i32 .and. a_of(test) /= t_i64 .or. .not. is_constant(y_of(test))) return
    limit = n_of(y_of(test))
    if (.not. is_short(start) .or. .not. is_short(step) .or. .not. is_short(limit)) return
    if (code_of(test) /= o_less_equal) limit = limit - 1
    if (x_of(test) == i) limit = limit + step
    if (x_of(test) /= i .and. x_of(test) /= next) return
    if (code_of(test) == o_not_equal .and. start > limit) return
    low = start
    high = max(start, limit)
  end subroutine find_counter_range

  ! The memory of v is there also in block b, where the program does not load it. What a called procedure knows holds from its
  ! beginning on: its caller may have asked before if the argument is present
  function can_always_be_loaded(v, b) result(answer)
    integer, intent(in) :: v, b
    logical :: answer
    integer :: f, x
    integer(int64) :: at
    answer = is_in_variable(v)
    if (.not. answer) answer = is_in_known_table(v)
    f = fact_of(v)
    do while (f > 0 .and. .not. answer)
      at = n_of(v)
      x = final_value((fact_base(f)))
      if (x == 0) then                               ! never written
        f = fact_outside(f)
        cycle
      end if
      if (code_of(x) == o_add) then
        if (is_constant(y_of(x))) then
          at = at - n_of(y_of(x))
          x = final_value((x_of(x)))
        end if
      end if
      if (x == x_of(v) .and. at >= 0 .and. at + type_bytes(type_of(v)) <= fact_bytes(f)) answer = holds_in((fact_scope(f)), b)
      f = fact_outside(f)
    end do
  end function can_always_be_loaded

  function holds_in(scope, b) result(answer)
    integer, intent(in) :: scope, b
    logical :: answer
    integer :: start
    answer = scope <= s_own
    if (answer) return
    start = final_block((scope_start(scope)))
    if (is_reached(start)) answer = dominates(start, b)
  end function holds_in

  ! The memory of the load v is there at the end of block b, because the program has just used another part of the same object
  function is_in_used_object(v, b) result(answer)
    integer, intent(in) :: v, b
    logical :: answer, is_known
    integer :: f, x, w, p, left
    integer(int64) :: at, before_it, bytes
    answer = .false.
    bytes = 0
    before_it = 0
    f = fact_of(v)
    do while (f > 0 .and. bytes == 0)
      at = n_of(v)
      before_it = 0
      x = final_value((fact_base(f)))
      if (x == 0) then                               ! never written
        f = fact_outside(f)
        cycle
      end if
      if (code_of(x) == o_add) then
        if (is_constant(y_of(x))) then
          before_it = n_of(y_of(x))
          at = at - before_it
          x = final_value((x_of(x)))
        end if
      end if
      if (x == final_value(x_of(v)) .and. at >= 0 .and. at + type_bytes(type_of(v)) <= -fact_bytes(f)) bytes = -fact_bytes(f)
      f = fact_outside(f)
    end do
    if (bytes == 0) return
    x = final_value(x_of(v))
    p = b
    do left = 1, 4
      is_known = .true.                              ! what was used stays: no call in block p
      w = first_of(p)
      do while (w > 0)
        if (code_of(w) == o_call .or. code_of(w) == o_call_address) then
          is_known = .false.
          answer = .false.
        else if ((code_of(w) == o_load .or. code_of(w) == o_store) .and. index_of(w) == 0) then
          at = n_of(w) - before_it
          if (final_value(x_of(w)) == x .and. at >= 0 .and. at < bytes) answer = .true.
        end if
        w = next_of(w)
      end do
      if (answer .or. .not. is_known) return
      if (before_count(p) /= 1) return
      p = before(before_first(p))
    end do
  end function is_in_used_object

  ! A comparison that no jump needs itself, but that is joined with others, as those in front of a loop with lanes
  function is_part_of_question(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: w
    answer = .false.
    if (code_of(v) < o_equal .or. code_of(v) > o_greater_equal .or. lanes_of(v) > 0) return
    w = next_of(v)
    if (w == 0) return
    answer = code_of(w) == o_and .and. (x_of(w) == v .or. y_of(w) == v)
  end function is_part_of_question

  function is_worth_it(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: code
    code = code_of(v)
    answer = .false.
    if (.not. is_pure(code)) return
    if (code == o_local .or. code == o_parameter) return
    if (code >= o_equal .and. code <= o_greater_equal) return              ! a jump needs it where it stands
    if (code == o_divide .or. code == o_remainder) then
      if (.not. type_is_real(type_of(v))) return     ! it could stop the program
    end if
    answer = .true.
    if (code == o_constant) then                     ! the others are made where they are used
      answer = .not. type_is_real(type_of(v))
      if (answer) answer = .not. is_short(n_of(v))
    end if
  end function is_worth_it

  function is_pure_call(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (code_of(v) == o_call) answer = n_of(v) == m_pure
  end function is_pure_call

  function has_same_operands(v, h) result(answer)    ! of a call
    integer, intent(in) :: v, h
    logical :: answer
    integer :: k
    answer = .true.
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (.not. is_outside((operand(k)), h)) answer = .false.
    end do
  end function has_same_operands

  function runs_always(b, h) result(answer)          ! in each round of the loop h
    integer, intent(in) :: b, h
    logical :: answer
    integer :: k
    answer = .true.
    do k = before_first(h), before_first(h) + before_count(h) - 1
      if (.not. dominates(h, before(k))) cycle
      if (.not. dominates(b, before(k))) answer = .false.
    end do
  end function runs_always

  ! The first round of the loop h comes to the load v in block b, whatever it finds: it cannot leave the loop or call something before
  function is_reached_first(v, b, h) result(answer)
    integer, intent(in) :: v, b, h
    logical :: answer
    integer :: i, c, w
    answer = .false.
    if (.not. runs_always(b, h)) return
    w = first_of(b)
    do while (w > 0 .and. w /= v)
      if (is_call(code_of(w))) return
      w = next_of(w)
    end do
    do i = 1, reached_count
      c = sequence(i)
      if (c == b .or. .not. is_in_loop(c, h)) cycle
      if (dominates(b, c)) cycle
      if (end_kind(c) /= e_jump .and. end_kind(c) /= e_branch) return
      if (.not. is_in_loop((final_block(to_1(c))), h)) return
      if (end_kind(c) == e_branch) then
        if (.not. is_in_loop((final_block(to_2(c))), h)) return
      end if
      w = first_of(c)
      do while (w > 0)
        if (is_call(code_of(w))) return
        w = next_of(w)
      end do
    end do
    answer = .true.
  end function is_reached_first

  function is_same_in(v, h) result(answer)
    integer, intent(in) :: v, h
    logical :: answer
    answer = is_outside((x_of(v)), h)
    if (answer) answer = is_outside((y_of(v)), h)
    if (answer) answer = is_outside((z_of(v)), h)
  end function is_same_in

  function is_outside(x, h) result(answer)           ! an operand that is known in front of the loop
    integer, intent(in) :: x, h
    logical :: answer
    answer = .true.
    if (x == 0) return
    if (code_of(x) == o_local .or. code_of(x) == o_parameter) return
    if (is_constant(x)) then
      if (type_is_real(type_of(x)) .or. is_short(n_of(x))) return
    end if
    answer = .not. is_in_loop((block_of(x)), h)
  end function is_outside

  ! ------ Counters

  ! A counter with 32 bits that is needed with 64 gets a second one with 64 bits. The first often becomes unused
  subroutine widen_counters(is_first, is_changed)    ! is_first: of this procedure. Later, a wide counter can be there already
    logical, intent(in) :: is_first
    logical, intent(out) :: is_changed
    integer :: i, b, v, next, first
    is_changed = .false.
    call grow(wide_of, values_count + 1)
    first = widened + 1
    if (is_first) first = 1
    widened = values_count
    do i = first, values_count
      wide_of(i) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      if (loop_head(b) == 0) cycle
      v = first_of(b)
      do while (v > 0)
        next = next_of(v)
        if (code_of(v) == o_convert) then
          if (a_of(v) == t_i32 .and. (type_of(v) == t_i64 .or. type_of(v) == t_u64)) then
            if (code_of(x_of(v)) == c_phi) call widen(v, is_changed)
            if (code_of(x_of(v)) /= c_phi) call widen_index(v, is_changed)
          end if
        end if
        v = next
      end do
    end do
  end subroutine widen_counters

  subroutine widen(v, is_changed)
    integer, intent(in) :: v
    logical, intent(inout) :: is_changed
    integer :: i, h, k, start, step, w, x, first, number, type
    i = x_of(v)
    if (code_of(i) /= c_phi .or. i > widened) return
    if (wide_of(i) > 0) then                         ! both types have the same bits
      w = final_value((wide_of(i)))
      if (block_of(w) == block_of(i)) then
        call replace(v, w)
        is_changed = .true.
        return
      end if
    end if
    h = block_of(i)
    if (loop_head(h) /= h .or. y_of(i) /= 2) return
    k = x_of(i)
    if (operand_from(k) /= front(h)) k = k + 1
    if (operand_from(k) /= front(h)) return
    start = operand(k)
    step = operand(2*x_of(i) + 1 - k)
    if (code_of(step) /= o_add .or. type_of(step) /= t_i32) return
    if (x_of(step) /= i .or. .not. is_constant(y_of(step))) return
    if (n_of(y_of(step)) < -1024 .or. n_of(y_of(step)) > 1024) return
    type = type_of(v)
    x = make_value(o_convert, type, start, 0, 0_int64)
    a_of(x) = t_i32
    call link_last(front(h), x)
    first = new_operands(2)
    w = make_value(c_phi, type, first, 2, 0_int64)
    number = make_value(o_constant, type, 0, 0, n_of(y_of(step)))
    call link_before(number, step)
    k = make_value(o_add, type, w, number, 0_int64)
    call link_before(k, step)
    operand(first) = x
    operand_from(first) = front(h)
    operand(first + 1) = k
    operand_from(first + 1) = operand_from(x_of(i))
    if (operand_from(first + 1) == front(h)) operand_from(first + 1) = operand_from(x_of(i) + 1)
    call link_first(h, w)
    wide_of(i) = w
    call replace(v, w)
    is_changed = .true.
  end subroutine widen

  ! An index such as i*n + k with 32 bits is calculated with 64 from the counter i, a factor and a rest that stay the same, if the
  ! factor is only known at run time. Then strides.f90 needs no product
  subroutine widen_index(v, is_changed)
    integer, intent(in) :: v
    logical, intent(inout) :: is_changed
    integer :: h, i, factor, rest, w
    integer(int64) :: times
    logical :: fits
    h = loop_head(block_of(v))
    if (front(h) == 0) return
    i = 0
    factor = 0
    rest = 0
    fits = .true.
    call take_apart((x_of(v)), h, 4, .false., (type_of(v)), i, factor, times, rest, fits)
    if (.not. fits .or. i == 0 .or. factor /= -1) return
    if (has_loop_inside(h)) return                   ! another counter would only take a register from it
    if (.not. is_in_address(v, h, 4)) return         ! lanes calculate other numbers faster with 32 bits
    factor = 0
    call take_apart((x_of(v)), h, 4, .true., (type_of(v)), i, factor, times, rest, fits)
    w = make_value(o_convert, (type_of(v)), i, 0, 0_int64)
    a_of(w) = t_i32
    call link_before(w, v)
    i = make_value(o_multiply, (type_of(v)), w, factor, 0_int64)
    call link_before(i, v)
    call widen(w, is_changed)
    w = i
    if (times /= 1) then                             ! apart, because other indices can be other multiples of the same product
      w = constant_in_front(times, (type_of(v)), h)
      w = make_value(o_multiply, (type_of(v)), i, w, 0_int64)
      call link_before(w, v)
      i = w
    end if
    if (rest > 0) then
      w = make_value(o_add, (type_of(v)), i, rest, 0_int64)
      call link_before(w, v)
    end if
    call replace(v, w)
    is_changed = .true.
  end subroutine widen_index

  recursive function is_in_address(v, h, depth) result(answer)           ! of a load or store in the loop h
    integer, intent(in) :: v, h, depth
    logical :: answer
    integer :: i, w
    answer = .false.
    do i = 1, reached_count
      if (loop_head(sequence(i)) /= h) cycle
      w = first_of(sequence(i))
      do while (w > 0 .and. .not. answer)
        if (code_of(w) == o_load .or. code_of(w) == o_store) then
          answer = final_value(x_of(w)) == v
        else if (depth > 0 .and. (code_of(w) == o_add .or. code_of(w) == o_subtract .or. code_of(w) == o_multiply)) then
          if (final_value(x_of(w)) == v .or. final_value(y_of(w)) == v) answer = is_in_address(w, h, depth - 1)
        end if
        w = next_of(w)
      end do
      if (answer) return
    end do
  end function is_in_address

  function has_loop_inside(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: k
    answer = .true.
    do k = 1, reached_count
      if (loop_head(sequence(k)) /= sequence(k)) cycle
      if (loop_before(sequence(k)) == h) return
    end do
    answer = .false.
  end function has_loop_inside

  ! x = i*factor*times + rest with a counter i of the loop h. 0: nothing of this kind. Without is_final nothing is made, and a factor
  ! is 1 for a constant, or else -1
  recursive subroutine take_apart(x, h, depth, is_final, type, i, factor, times, rest, fits)
    integer, intent(in) :: x, h, depth, type
    logical, intent(in) :: is_final
    integer, intent(inout) :: i
    integer, intent(out) :: factor, rest
    integer(int64), intent(out) :: times
    logical, intent(inout) :: fits
    integer :: a, b, other_factor, other_rest
    integer(int64) :: other_times
    factor = 0
    times = 1
    rest = 0
    if (.not. fits) return
    if (is_outside(x, h)) then
      rest = 1
      if (is_final) rest = in_front(o_convert, type, x, 0, h)
      return
    end if
    fits = .false.
    if (code_of(x) == c_phi) then
      if (i > 0 .and. i /= x) return
      if (.not. can_be_wide(x, h)) return
      i = x
      factor = 1
      if (is_final) factor = constant_in_front(1_int64, type, h)
      fits = .true.
      return
    end if
    if (depth == 0 .or. type_of(x) /= t_i32) return
    if (code_of(x) /= o_add .and. code_of(x) /= o_subtract .and. code_of(x) /= o_multiply) return
    a = final_value(x_of(x))
    b = final_value(y_of(x))
    if (code_of(x) == o_multiply) then
      if (is_outside(a, h)) then
        b = a
        a = final_value(y_of(x))
      end if
      if (.not. is_outside(b, h)) return
    end if
    fits = .true.
    call take_apart(a, h, depth - 1, is_final, type, i, factor, times, rest, fits)
    if (.not. fits) return
    if (code_of(x) == o_multiply) then
      if (.not. is_final) then
        if (.not. is_constant(b)) factor = -1
        return
      end if
      if (is_constant(b)) times = times*n_of(b)
      b = in_front(o_convert, type, b, 0, h)
      if (.not. is_constant(b)) factor = in_front(o_multiply, type, factor, b, h)
      if (rest > 0) rest = in_front(o_multiply, type, rest, b, h)
      return
    end if
    call take_apart(b, h, depth - 1, is_final, type, i, other_factor, other_times, other_rest, fits)
    if (.not. fits) return
    if (is_final) then
      if (factor == 0 .and. code_of(x) == o_add) then
        times = other_times
      else if (other_factor > 0) then
        if (times /= 1) factor = in_front(o_multiply, type, factor, constant_in_front(times, type, h), h)
        if (other_times /= 1) other_factor = in_front(o_multiply, type, other_factor, constant_in_front(other_times, type, h), h)
        times = 1
      end if
      call join(factor, other_factor, code_of(x), type, h)
      call join(rest, other_rest, code_of(x), type, h)
    else
      if (factor == 0 .or. other_factor == -1) factor = other_factor
      if (rest == 0) rest = other_rest
    end if
  end subroutine take_apart

  subroutine join(x, y, code, type, h)               ! x = x + y or x - y in front of the loop, 0: no number
    integer, intent(inout) :: x
    integer, intent(in) :: y, code, type, h
    if (y == 0) return
    if (x == 0 .and. code == o_add) then
      x = y
      return
    end if
    if (x == 0) x = constant_in_front(0_int64, type, h)
    x = in_front(code, type, x, y, h)
  end subroutine join

  function in_front(code, type, x, y, h) result(w)
    integer, intent(in) :: code, type, x, y, h
    integer :: w
    if (code == o_convert .and. is_constant(x)) then
      w = constant_in_front((n_of(x)), type, h)
      return
    end if
    w = make_value(code, type, x, y, 0_int64)
    if (code == o_convert) a_of(w) = t_i32
    call link_last(front(h), w)
  end function in_front

  function constant_in_front(n, type, h) result(w)
    integer(int64), intent(in) :: n
    integer, intent(in) :: type, h
    integer :: w
    w = make_value(o_constant, type, 0, 0, n)
    call link_last(front(h), w)
  end function constant_in_front

  function can_be_wide(i, h) result(answer)          ! widen finds the counter i of the loop h suitable
    integer, intent(in) :: i, h
    logical :: answer
    integer :: k, step
    answer = .false.
    if (i > widened .or. block_of(i) /= h .or. type_of(i) /= t_i32 .or. y_of(i) /= 2) return
    k = x_of(i)
    if (operand_from(k) /= front(h)) k = k + 1
    if (operand_from(k) /= front(h)) return
    step = operand(2*x_of(i) + 1 - k)
    if (code_of(step) /= o_add .or. type_of(step) /= t_i32) return
    if (x_of(step) /= i .or. .not. is_constant(y_of(step))) return
    answer = n_of(y_of(step)) >= -1024 .and. n_of(y_of(step)) <= 1024
  end function can_be_wide

end module loops
