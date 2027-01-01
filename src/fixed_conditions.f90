! A condition that is the same in every round of a loop moves in front of it: the loop is then there twice, once for each answer.
! Types of objects, options and checks become free this way, and each copy has only the operations of its case.
!
! An array argument can have a distance between its elements, which its description knows at run time. Nearly always it is the
! size of an element. split_for_strides asks for that in front of loops inside each other, and one copy has a constant there.
module fixed_conditions
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: o_constant, o_copy_memory, o_equal, o_greater_equal, o_load, o_store, o_add, o_subtract, o_multiply, o_and, &
                t_i32, t_i64, t_u64, type_bytes
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, a_of, n_of, block_of, next_of, first_of, operand, &
                    operand_from, order, order_count, block_count, end_kind, end_value, end_type, to_1, to_2, has_list, &
                    new_block, new_operands, make_value, link_first, link_last, link_before, resolve, final_value, grow, c_phi, &
                    e_jump, e_branch, e_switch, fact_of, facts, fact_scope, fact_object, fact_outside, fact_base, fact_bytes, &
                    add_fact, scopes, scope_start, final_block, s_own, case_first, case_count, case_total, case_number, &
                    case_to, grow_long, returns_twice
  use edges, only: sequence, reached_count, before_first, before_count, before, loop_head, dominates, successors, successor
  use loops, only: front_of, is_in_loop, is_outside
  implicit none
  private
  public :: split_loops, split_for_strides

  integer, parameter :: longest = 400, most_new = 1500                 ! values of a loop, and of all copies in a procedure
  integer, parameter :: most_ways = 8, most_uses = 200
  integer, allocatable :: is_member(:), block_copy(:)          ! of each block: number of the loop that is split now, its copy
  integer, allocatable :: copy_of(:), fact_copy(:), scope_copy(:)
  integer, allocatable :: members(:)
  integer :: member_count, first_new, first_fact, first_scope
  integer :: ways, way(most_ways)                    ! blocks behind the loop
  logical :: is_own(most_ways)                                         ! only the loop leads there
  integer :: uses, used(most_uses), use_way(most_uses), use_value(most_uses), use_place(most_uses)
  integer :: use_phi(most_uses)
  integer, parameter :: most_strides = 8, most_places = 80, most_split = 12, next_dimension = 24
  integer :: strides, stride(most_strides), bytes_of(most_strides)       ! a value, the bytes of an element
  integer :: places, place_value(most_places), place_stride(most_places) ! addresses that an access uses with a distance
  integer(int64) :: place_low(most_places), place_high(most_places)
  integer, allocatable :: factors(:)                 ! values from a description by which something is multiplied
  integer :: factor_count
  integer :: new_values
  !$omp threadprivate(is_member, block_copy, copy_of, fact_copy, scope_copy, members, member_count, first_new, first_fact)
  !$omp threadprivate(first_scope, ways, way, is_own, uses, used, use_way, use_value, use_place, use_phi, new_values)
  !$omp threadprivate(strides, stride, bytes_of, places, place_value, place_stride, place_low, place_high)
  !$omp threadprivate(factors, factor_count)
  integer, parameter :: at_x = -1, at_y = -2, at_z = -3, at_end = -4   ! places of a use, otherwise the number of an operand

contains

  subroutine split_loops(is_first, is_changed)       ! one of them. Dominators, loops and their fronts are known
    logical, intent(in) :: is_first                  ! of this procedure
    logical, intent(out) :: is_changed
    integer :: i, h, total, condition, length
    is_changed = .false.
    if (is_first) new_values = 0
    if (returns_twice) return
    total = reached_count
    call grow(is_member, block_count + 1)
    do i = 1, block_count
      is_member(i) = 0
    end do
    do i = 1, total
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (front_of(h) == 0) cycle
      if (end_kind(front_of(h)) /= e_jump) cycle
      call find_members(h, i, total, length)
      condition = 0
      if (length <= longest .and. ways <= most_ways) condition = asking_member(h)
      if (condition == 0 .or. new_values + length > most_new) cycle
      if (.not. knows_uses()) cycle
      new_values = new_values + length
      call split_loop(h, condition)
      is_changed = .true.
      return
    end do
  end subroutine split_loops

  subroutine split_for_strides(is_changed)           ! dominators, loops and their fronts are known. All that fit
    logical, intent(out) :: is_changed
    integer :: i, h, k, length, total, count, condition, f
    is_changed = .false.
    if (returns_twice) return
    new_values = 0
    call find_factors()
    if (factor_count == 0) return
    total = reached_count
    count = 0
    call grow(is_member, block_count + 1)
    do i = 1, block_count
      is_member(i) = 0
    end do
    do i = 1, total
      h = sequence(i)
      if (loop_head(h) /= h .or. is_member(h) < 0) cycle
      f = front_of(h)
      if (f == 0) cycle
      if (end_kind(f) /= e_jump) cycle
      call find_members(h, i, total, length)
      if (length > longest .or. ways > most_ways .or. new_values + length > most_new) cycle
      call find_strides(h)
      if (strides == 0) cycle
      if (.not. knows_uses()) cycle
      new_values = new_values + length
      condition = asked_strides(f)
      call copy_loop(h, f, condition)
      do k = 1, member_count
        call use_constants((members(k)))
        is_member(members(k)) = -1                   ! ready, with the loops in it
      end do
      is_changed = .true.
      count = count + 1
      if (count == most_split) return
    end do
  end subroutine split_for_strides

  subroutine find_factors()
    integer :: i, v
    factor_count = 0
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == o_multiply .and. (type_of(v) == t_i64 .or. type_of(v) == t_u64)) then
          call resolve(v)
          call note_factor((x_of(v)))
          call note_factor((y_of(v)))
        end if
        v = next_of(v)
      end do
    end do
  end subroutine find_factors

  subroutine note_factor(x)
    integer, intent(in) :: x
    integer :: k
    if (code_of(x) /= o_load) return
    do k = factor_count, max(1, factor_count - 50), -1
      if (factors(k) == x) return
    end do
    factor_count = factor_count + 1
    call grow(factors, factor_count)
    factors(factor_count) = x
  end subroutine note_factor

  function is_first_dimension(s) result(answer)      ! the description has the distances of the dimensions one after the other
    integer, intent(in) :: s
    logical :: answer
    integer :: k, x
    answer = .false.
    if (code_of(s) /= o_load) return
    do k = 1, factor_count
      x = factors(k)
      if (final_value(x_of(x)) == final_value(x_of(s)) .and. n_of(x) == n_of(s) - next_dimension) return
    end do
    answer = .true.
  end function is_first_dimension

  subroutine find_strides(h)                         ! of the loops within h, by which their own counters are multiplied
    integer, intent(in) :: h
    integer :: i, k, b, v
    logical :: is_nest
    strides = 0
    places = 0
    is_nest = .false.
    do i = 1, member_count
      is_nest = is_nest .or. loop_head(members(i)) /= h
    end do
    do i = 1, member_count
      b = members(i)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == o_load .or. code_of(v) == o_store) call find_in_sum((x_of(v)), v, h, (loop_head(b)), 1)
        v = next_of(v)
      end do
    end do
    if (.not. is_nest) call keep_neighbours()
    do i = 1, places
      k = place_stride(i)
      if (k == 0) cycle
      if (place_high(i) - place_low(i) > bytes_of(k)) bytes_of(k) = int(min(place_high(i) - place_low(i), 4096_int64))
    end do
  end subroutine find_strides

  ! A single loop needs the question only for elements side by side, which the rounds of a short loop within it have left.
  ! make_vectors asks for the others.
  subroutine keep_neighbours()
    integer :: i, k, v, kept, new_number(most_strides)
    do k = 1, strides
      new_number(k) = 0
    end do
    do i = 1, member_count
      v = first_of(members(i))
      do while (v > 0)
        if (code_of(v) == o_add) then
          k = stride_of((x_of(v)))
          if (k == 0) k = stride_of((y_of(v)))
          if (k > 0) new_number(k) = 1
        end if
        v = next_of(v)
      end do
    end do
    kept = 0
    do k = 1, strides
      if (new_number(k) == 0) cycle
      kept = kept + 1
      new_number(k) = kept
      stride(kept) = stride(k)
      bytes_of(kept) = bytes_of(k)
    end do
    strides = kept
    do i = 1, places
      place_stride(i) = new_number(place_stride(i))
    end do
  end subroutine keep_neighbours

  function stride_of(x) result(k)                    ! x is this stride or a fixed multiple of it, 0: of none
    integer, intent(in) :: x
    integer :: k
    do k = 1, strides
      if (x == stride(k)) return
      if (code_of(x) /= o_multiply) cycle
      if (x_of(x) == stride(k) .and. code_of(y_of(x)) == o_constant) return
      if (y_of(x) == stride(k) .and. code_of(x_of(x)) == o_constant) return
    end do
    k = 0
  end function stride_of

  function multiple(x, k) result(number)             ! bytes of x, for which stride_of gives k
    integer, intent(in) :: x, k
    integer(int64) :: number
    number = bytes_of(k)
    if (x == stride(k)) return
    if (x_of(x) == stride(k)) then
      number = number*n_of(y_of(x))
    else
      number = number*n_of(x_of(x))
    end if
  end function multiple

  recursive subroutine find_in_sum(x, v, h, inner, depth)
    integer, intent(in) :: x, v, h, inner, depth
    if (depth > 8) return
    if (is_outside(x, inner)) return
    if (code_of(x) == o_add .or. code_of(x) == o_subtract) then
      call find_in_sum((x_of(x)), v, h, inner, depth + 1)
      call find_in_sum((y_of(x)), v, h, inner, depth + 1)
    else if (code_of(x) == o_multiply) then
      if (is_outside((y_of(x)), h) .and. .not. is_outside((x_of(x)), inner)) call note_stride((y_of(x)), v)
      if (is_outside((x_of(x)), h) .and. .not. is_outside((y_of(x)), inner)) call note_stride((x_of(x)), v)
    end if
  end subroutine find_in_sum

  subroutine note_stride(s, v)                       ! the access v moves by s
    integer, intent(in) :: s, v
    integer :: i, k
    if (.not. is_first_dimension(s)) return
    k = 0
    do i = 1, strides
      if (stride(i) == s) k = i
    end do
    if (k == 0) then
      if (strides == most_strides) return
      strides = strides + 1
      k = strides
      stride(k) = s
      bytes_of(k) = 0
    end if
    do i = 1, places
      if (place_value(i) /= x_of(v) .or. place_stride(i) /= k) cycle
      place_low(i) = min(place_low(i), n_of(v))
      place_high(i) = max(place_high(i), n_of(v) + type_bytes(type_of(v)))
      return
    end do
    if (places == most_places) return
    places = places + 1
    place_value(places) = x_of(v)
    place_stride(places) = k
    place_low(places) = n_of(v)
    place_high(places) = n_of(v) + type_bytes(type_of(v))
    bytes_of(k) = max(bytes_of(k), type_bytes(type_of(v)))
  end subroutine note_stride

  function asked_strides(f) result(condition)        ! at the end of f: does each have the size of an element?
    integer, intent(in) :: f
    integer :: condition, k, v, w
    condition = 0
    do k = 1, strides
      v = make_value(o_constant, t_i64, 0, 0, int(bytes_of(k), int64))
      call link_last(f, v)
      w = make_value(o_equal, t_i32, stride(k), v, 0_int64)
      a_of(w) = t_i64
      call link_last(f, w)
      if (condition > 0) then
        w = make_value(o_and, t_i32, condition, w, 0_int64)
        call link_last(f, w)
      end if
      condition = w
    end do
  end function asked_strides

  subroutine use_constants(b)
    integer, intent(in) :: b
    integer :: v, w, k
    v = first_of(b)
    do while (v > 0)
      if (code_of(v) == o_multiply .or. code_of(v) == o_add .or. code_of(v) == o_subtract) then
        k = stride_of((x_of(v)))
        if (k > 0) then
          w = make_value(o_constant, (type_of(v)), 0, 0, multiple((x_of(v)), k))
          call link_before(w, v)
          x_of(v) = w
        end if
        k = stride_of((y_of(v)))
        if (k > 0) then
          w = make_value(o_constant, t_i64, 0, 0, multiple((y_of(v)), k))
          call link_before(w, v)
          y_of(v) = w
        end if
      end if
      v = next_of(v)
    end do
  end subroutine use_constants

  subroutine find_members(h, at, total, length)
    integer, intent(in) :: h, at, total
    integer, intent(out) :: length
    integer :: i, b, v, k, s
    length = 0
    member_count = 0
    ways = 0
    do i = at, total
      b = sequence(i)
      if (.not. is_in_loop(b, h)) cycle
      member_count = member_count + 1
      call grow(members, member_count)
      members(member_count) = b
      is_member(b) = h
      v = first_of(b)
      do while (v > 0)
        call resolve(v)
        if (code_of(v) /= o_constant) length = length + 1
        v = next_of(v)
      end do
      if (length > longest) return
    end do
    do i = 1, member_count
      b = members(i)
      do k = 1, successors(b)
        s = successor(b, k)
        if (is_member(s) /= h) call note_way(s, h)
      end do
      if (ways > most_ways) return
    end do
  end subroutine find_members

  function asking_member(h) result(b)                ! a block that asks for a condition known in front of the loop, 0: none
    integer, intent(in) :: h
    integer :: b, i
    do i = 1, member_count
      b = members(i)
      if (asks_fixed(b, h)) return
    end do
    b = 0
  end function asking_member

  function asks_fixed(b, h) result(answer)           ! both answers go on within the loop
    integer, intent(in) :: b, h
    logical :: answer
    integer :: v
    answer = .false.
    if (end_kind(b) == e_switch) then
      answer = switches_fixed(b, h)
      return
    end if
    if (end_kind(b) /= e_branch) return
    if (to_1(b) == to_2(b)) return
    if (is_member(to_1(b)) /= h .or. is_member(to_2(b)) /= h) return
    v = final_value(end_value(b))
    end_value(b) = v
    if (code_of(v) == o_constant) return
    answer = is_outside(v, h)
    if (answer .or. code_of(v) < o_equal .or. code_of(v) > o_greater_equal) return
    answer = is_outside((x_of(v)), h) .and. is_outside((y_of(v)), h)
  end function asks_fixed

  function switches_fixed(b, h) result(answer)
    integer, intent(in) :: b, h
    logical :: answer
    integer :: k
    answer = .false.
    if (case_count(b) == 0 .or. is_member(to_1(b)) /= h) return
    end_value(b) = final_value(end_value(b))
    do k = case_first(b), case_first(b) + case_count(b) - 1
      if (is_member(case_to(k)) /= h) return
    end do
    answer = is_outside((end_value(b)), h)
  end function switches_fixed

  subroutine note_way(s, h)
    integer, intent(in) :: s, h
    integer :: k
    do k = 1, min(ways, most_ways)
      if (way(k) == s) return
    end do
    ways = ways + 1
    if (ways > most_ways) return
    way(ways) = s
    is_own(ways) = .true.
    do k = before_first(s), before_first(s) + before_count(s) - 1
      if (is_member(before(k)) /= h) is_own(ways) = .false.
    end do
  end subroutine note_way

  ! What the loop calculates and others need: each such use lies behind one way out, where a phi will choose between the copies
  function knows_uses() result(answer)
    logical :: answer
    integer :: i, b, v, k, h
    answer = .false.
    uses = 0
    h = is_member(members(1))
    do i = 1, reached_count
      b = sequence(i)
      if (is_member(b) == h) cycle
      v = first_of(b)
      do while (v > 0)
        call resolve(v)
        if (has_list(code_of(v))) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            if (code_of(v) /= c_phi) then
              call note_use((operand(k)), b, v, k)
            else if (is_member(operand_from(k)) /= h) then
              call note_use((operand(k)), (operand_from(k)), v, k)
            end if
          end do
        else
          call note_use((x_of(v)), b, v, at_x)
          call note_use((y_of(v)), b, v, at_y)
        end if
        call note_use((z_of(v)), b, v, at_z)
        if (uses > most_uses) return
        v = next_of(v)
      end do
      end_value(b) = final_value(end_value(b))
      call note_use((end_value(b)), b, b, at_end)
      if (uses > most_uses) return
    end do
    answer = .true.
  end function knows_uses

  subroutine note_use(x, b, v, place)                ! of x in block b
    integer, intent(in) :: x, b, v, place
    integer :: k
    if (x == 0 .or. uses > most_uses) return
    if (block_of(x) == 0) return
    if (is_member(block_of(x)) /= is_member(members(1))) return
    uses = uses + 1
    if (uses > most_uses) return
    do k = 1, ways
      if (.not. is_own(k)) cycle
      if (.not. dominates(way(k), b)) cycle
      used(uses) = x
      use_way(uses) = way(k)
      use_value(uses) = v
      use_place(uses) = place
      return
    end do
    uses = most_uses + 1
  end subroutine note_use

  subroutine split_loop(h, asking)
    integer, intent(in) :: h, asking
    integer :: c, v, w, f, condition
    f = front_of(h)
    condition = end_value(asking)
    if (end_kind(asking) == e_switch) then           ! for the first case. The copy keeps the others
      v = make_value(o_constant, (type_of(condition)), 0, 0, (case_number(case_first(asking))))
      call link_last(f, v)
      condition = make_value(o_equal, t_i32, condition, v, 0_int64)
      a_of(condition) = type_of(v)
      call link_last(f, condition)
    else if (.not. is_outside(condition, h)) then
      v = make_value((code_of(condition)), (type_of(condition)), (x_of(condition)), (y_of(condition)), (n_of(condition)))
      a_of(v) = a_of(condition)
      z_of(v) = z_of(condition)
      if (.not. is_known_in(x_of(v), f)) then
        w = made_again((x_of(v)), f)                 ! it can move the arrays
        x_of(v) = w
      end if
      if (.not. is_known_in(y_of(v), f)) then
        w = made_again((y_of(v)), f)
        y_of(v) = w
      end if
      call link_last(f, v)
      condition = v
    end if
    call copy_loop(h, f, condition)
    c = block_copy(asking)                           ! here the condition does not hold
    if (end_kind(asking) == e_switch) then
      to_1(asking) = case_to(case_first(asking))
      case_first(c) = case_first(c) + 1
      case_count(c) = case_count(c) - 1
    else
      to_1(c) = to_2(c)
    end if
    if (end_kind(asking) == e_branch .or. case_count(c) == 0) then
      end_kind(c) = e_jump
      end_value(c) = 0
      to_2(c) = 0
    end if
    end_kind(asking) = e_jump
    end_value(asking) = 0
    to_2(asking) = 0
  end subroutine split_loop

  subroutine copy_loop(h, f, condition)              ! f, the block in front, goes to the copy if the condition does not hold
    integer, intent(in) :: h, f, condition
    integer :: i, c
    call prepare_copies()
    do i = 1, member_count
      c = new_block()
      call grow(block_copy, block_count)
      block_copy(members(i)) = c
      call grow(is_member, block_count)
      is_member(c) = 0
    end do
    do i = 1, member_count
      call copy_values(members(i))
    end do
    do i = 1, member_count
      call set_operands(members(i))
      call copy_end(members(i))
    end do
    call join_uses()
    do i = 1, ways
      call widen_phis(way(i))
    end do
    end_kind(f) = e_branch
    end_value(f) = condition
    to_1(f) = h
    to_2(f) = block_copy(h)
    call place_copies()
  end subroutine copy_loop

  function is_known_in(x, f) result(answer)          ! constants and addresses can stand within the loop
    integer, intent(in) :: x, f
    logical :: answer
    answer = .true.
    if (x > 0) answer = dominates(block_of(x), f)
  end function is_known_in

  function made_again(x, f) result(y)
    integer, intent(in) :: x, f
    integer :: y
    y = make_value((code_of(x)), (type_of(x)), (x_of(x)), (y_of(x)), (n_of(x)))
    a_of(y) = a_of(x)
    call link_last(f, y)
  end function made_again

  subroutine prepare_copies()
    integer :: i
    first_new = values_count + 1
    first_fact = facts + 1
    first_scope = scopes + 1
    call grow(copy_of, values_count + 1)
    call grow(fact_copy, facts + 1)
    call grow(scope_copy, scopes + 1)
    call grow(block_copy, block_count + 1)
    do i = 1, values_count
      copy_of(i) = 0
    end do
    do i = 1, facts
      fact_copy(i) = 0
    end do
    do i = 1, scopes
      scope_copy(i) = 0
    end do
  end subroutine prepare_copies

  function copied(x) result(y)
    integer, intent(in) :: x
    integer :: y
    y = x
    if (x == 0 .or. x >= first_new) return
    if (copy_of(x) > 0) y = copy_of(x)
  end function copied

  subroutine copy_values(b)                          ! the operands follow when all copies are there
    integer, intent(in) :: b
    integer :: v, w, first, k
    v = first_of(b)
    do while (v > 0)
      first = x_of(v)
      if (has_list(code_of(v))) first = new_operands((y_of(v)))
      w = make_value((code_of(v)), (type_of(v)), first, (y_of(v)), (n_of(v)))
      if (has_list(code_of(v))) then
        do k = 0, y_of(v) - 1
          operand(first + k) = operand(x_of(v) + k)
          operand_from(first + k) = operand_from(x_of(v) + k)
        end do
      end if
      z_of(w) = z_of(v)
      a_of(w) = a_of(v)
      call link_last((block_copy(b)), w)
      copy_of(v) = w
      v = next_of(v)
    end do
  end subroutine copy_values

  subroutine set_operands(b)
    integer, intent(in) :: b
    integer :: v, w, k, from, fact
    v = first_of(b)
    do while (v > 0)
      w = copy_of(v)
      if (has_list(code_of(v))) then
        do k = x_of(w), x_of(w) + y_of(w) - 1
          operand(k) = copied((operand(k)))
          if (code_of(v) /= c_phi) cycle
          from = operand_from(k)
          if (is_member(from) == is_member(b)) operand_from(k) = block_copy(from)
        end do
      else
        x_of(w) = copied((x_of(w)))
        y_of(w) = copied((y_of(w)))
      end if
      z_of(w) = copied((z_of(w)))
      call copy_fact((fact_of(v)), fact)
      fact_of(w) = fact
      if (code_of(v) == o_copy_memory) then
        call copy_fact((a_of(v)), fact)
        a_of(w) = fact
      end if
      v = next_of(v)
    end do
  end subroutine set_operands

  ! A scope that begins in the loop begins in the copy, too, as one of its own
  recursive subroutine copy_fact(fact, new)
    integer, intent(in) :: fact
    integer, intent(out) :: new
    integer :: outside, base, in_scope, start
    new = fact
    if (fact == 0) return
    if (fact_copy(fact) > 0) then
      new = fact_copy(fact)
      return
    end if
    call copy_fact((fact_outside(fact)), outside)
    base = final_value((fact_base(fact)))
    if (base > 0) base = copied(base)
    in_scope = fact_scope(fact)
    if (in_scope > s_own) then
      start = final_block((scope_start(in_scope)))
      if (is_member(start) == is_member(members(1))) then
        if (scope_copy(in_scope) == 0) then
          scopes = scopes + 1
          call grow(scope_start, scopes)
          scope_start(scopes) = block_copy(start)
          scope_copy(in_scope) = scopes
        end if
        in_scope = scope_copy(in_scope)
      end if
    end if
    if (outside /= fact_outside(fact) .or. in_scope /= fact_scope(fact) .or. base /= final_value((fact_base(fact)))) then
      call add_fact(in_scope, (fact_object(fact)), outside, (fact_bytes(fact)), new)
      fact_base(new) = base
    end if
    fact_copy(fact) = new
  end subroutine copy_fact

  subroutine copy_end(b)
    integer, intent(in) :: b
    integer :: c, k, first
    c = block_copy(b)
    end_kind(c) = end_kind(b)
    end_value(c) = copied((final_value(end_value(b))))
    end_type(c) = end_type(b)
    to_1(c) = target_of((to_1(b)), b)
    to_2(c) = target_of((to_2(b)), b)
    if (end_kind(b) /= e_switch) return
    first = case_total + 1
    case_total = case_total + case_count(b)
    call grow_long(case_number, case_total)
    call grow(case_to, case_total)
    do k = 0, case_count(b) - 1
      case_number(first + k) = case_number(case_first(b) + k)
      case_to(first + k) = target_of((case_to(case_first(b) + k)), b)
    end do
    case_first(c) = first
    case_count(c) = case_count(b)
  end subroutine copy_end

  function target_of(s, b) result(t)
    integer, intent(in) :: s, b
    integer :: t
    t = s
    if (s == 0) return
    if (is_member(s) == is_member(b)) t = block_copy(s)
  end function target_of

  subroutine widen_phis(s)                           ! behind the loop: also from the copy
    integer, intent(in) :: s
    integer :: v, k, first, count
    v = first_of(s)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      first = new_operands(2*y_of(v))
      count = y_of(v)
      do k = 0, y_of(v) - 1
        operand(first + k) = operand(x_of(v) + k)
        operand_from(first + k) = operand_from(x_of(v) + k)
        if (is_member(operand_from(first + k)) /= is_member(members(1))) cycle
        operand(first + count) = copied((operand(first + k)))
        operand_from(first + count) = block_copy(operand_from(first + k))
        count = count + 1
      end do
      x_of(v) = first
      y_of(v) = count
      v = next_of(v)
    end do
  end subroutine widen_phis

  subroutine join_uses()                             ! the phis get what comes from the copies in widen_phis
    integer :: i, j, phi, first, count, k, s
    do i = 1, uses
      phi = 0
      do j = 1, i - 1
        if (used(j) == used(i) .and. use_way(j) == use_way(i)) phi = use_phi(j)
        if (phi > 0) exit
      end do
      if (phi == 0) then
        s = use_way(i)
        first = new_operands((before_count(s)))
        count = 0
        do k = before_first(s), before_first(s) + before_count(s) - 1
          operand(first + count) = used(i)
          operand_from(first + count) = before(k)
          count = count + 1
        end do
        phi = make_value(c_phi, (type_of(used(i))), first, count, 0_int64)
        fact_of(phi) = fact_of(used(i))
        call link_first(s, phi)
      end if
      use_phi(i) = phi
      select case (use_place(i))
      case (at_x)
        x_of(use_value(i)) = phi
      case (at_y)
        y_of(use_value(i)) = phi
      case (at_z)
        z_of(use_value(i)) = phi
      case (at_end)
        end_value(use_value(i)) = phi
      case default
        operand(use_place(i)) = phi
      end select
    end do
  end subroutine join_uses

  subroutine place_copies()                          ! behind the last block of the loop
    integer :: i, k, last
    last = 0
    do i = 1, order_count
      if (is_member(order(i)) == is_member(members(1))) last = i
    end do
    call grow(order, order_count + member_count)
    do i = order_count, last + 1, -1
      order(i + member_count) = order(i)
    end do
    k = last
    order_count = order_count + member_count
    do i = 1, last
      if (is_member(order(i)) /= is_member(members(1))) cycle
      k = k + 1
      order(k) = block_copy(order(i))
    end do
  end subroutine place_copies

end module fixed_conditions
