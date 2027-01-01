! Branches that need no jump: a condition already known here or on one of the ways, and values chosen by a condition.
module branches
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, type_bytes, t_i32, t_i64, t_f32, t_f64, o_constant, o_load, o_store, o_add, o_local, &
                o_parameter, o_divide, o_remainder, o_multiply, o_equal, o_not_equal, o_less, o_less_equal, &
                o_greater, o_greater_equal
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, next_of, before_of, block_of, same_as, operand, &
                    operand_from, first_of, last_of, end_kind, end_value, to_1, to_2, has_list, make_value, link_last, unlink, &
                    is_pure, is_constant, grow, c_phi, c_bits, c_select, e_jump, e_branch, order, link_first, a_of, &
                    index_of, scale_of, lanes_of, final_value, fact_of, link_before, new_operands
  use edges, only: sequence, reached_count, before_first, before_count, before, dominates, comes_before, replace_successor, &
                   add_from, add_edge, above
  use loops, only: is_in_used_object
  use processor, only: is_arm64
  implicit none
  private
  public :: simplify_branches

  integer, allocatable :: uses(:)
  logical :: are_counted
  !$omp threadprivate(uses, are_counted, store_of)
  integer, parameter :: most_moved = 4, most_chosen = 2, most_ways = 8, deepest_tree = 8
  integer :: store_of(most_ways)

contains

  subroutine simplify_branches(is_changed)           ! dominators are known. The blocks have to be tidied after a change
    logical, intent(out) :: is_changed
    integer :: i
    is_changed = .false.
    are_counted = .false.
    do i = 1, reached_count
      call use_known(sequence(i), is_changed)
    end do
    if (is_changed) return
    do i = 1, reached_count
      if (end_kind(sequence(i)) /= e_branch) cycle
      call pass_known(sequence(i), is_changed)
    end do
    if (is_changed) return
    do i = 1, reached_count
      call join_stores(sequence(i), is_changed)
    end do
    do i = 1, reached_count
      if (end_kind(sequence(i)) /= e_branch) cycle
      call choose_values(sequence(i), is_changed)
      if (end_kind(sequence(i)) == e_branch) call choose_place(sequence(i), is_changed)
    end do
  end subroutine simplify_branches

  ! Behind a branch its condition is a constant: for later branches, and for phis that get it from there
  subroutine use_known(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: v, k, p, n
    if (end_kind(b) == e_branch) then
      n = known_condition((end_value(b)), b)
      if (n >= 0) then
        end_value(b) = number(n)
        is_changed = .true.
      end if
    end if
    v = first_of(b)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (.not. type_is_real(type_of(v)) .and. type_bytes(type_of(v)) == 4) then
        do k = x_of(v), x_of(v) + y_of(v) - 1
          if (.not. is_comparison(operand(k))) cycle
          p = operand_from(k)
          n = known_condition((operand(k)), p)
          if (n < 0) n = known_behind((operand(k)), p, b)
          if (n < 0) cycle
          p = number(n)
          operand(k) = p
          is_changed = .true.
        end do
      end if
      v = next_of(v)
    end do
  end subroutine use_known

  function known_condition(v, b) result(n)           ! of v in block b: 1 holds, 0 does not, -1 not known
    integer, intent(in) :: v, b
    integer :: n, t, steps
    integer, parameter :: most_steps = 30            ! up the dominators, so that the time stays linear
    n = -1
    if (.not. is_comparison(v)) return
    t = b
    do steps = 1, most_steps
      if (above(t) == 0) return
      if (before_count(t) == 1) n = known_behind(v, (above(t)), t)
      if (n >= 0) return
      t = above(t)
    end do
  end function known_condition

  function known_behind(v, p, b) result(n)           ! on the edge from p to b
    integer, intent(in) :: v, p, b
    integer :: n, c
    n = -1
    if (end_kind(p) /= e_branch .or. to_1(p) == to_2(p)) return
    if (to_1(p) /= b .and. to_2(p) /= b) return
    c = end_value(p)
    if (c == v) then
      n = 1
    else if (is_comparison(c)) then
      if (x_of(c) /= x_of(v) .or. y_of(c) /= y_of(v) .or. a_of(c) /= a_of(v) .or. type_is_real(a_of(v))) return
      if (.not. are_opposite((code_of(c)), (code_of(v)))) return
      n = 0
    end if
    if (n >= 0 .and. to_2(p) == b) n = 1 - n
  end function known_behind

  function is_comparison(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (v > 0) answer = code_of(v) >= o_equal .and. code_of(v) <= o_greater_equal
  end function is_comparison

  function are_opposite(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = a == o_equal .and. b == o_not_equal .or. a == o_not_equal .and. b == o_equal .or. &
             a == o_less .and. b == o_greater_equal .or. a == o_greater_equal .and. b == o_less .or. &
             a == o_greater .and. b == o_less_equal .or. a == o_less_equal .and. b == o_greater
  end function are_opposite

  function number(n) result(v)
    integer, intent(in) :: n
    integer :: v
    v = make_value(o_constant, t_i32, 0, 0, int(n, int64))
    call link_first(order(1), v)
  end function number

  subroutine count_uses()
    integer :: i, v, k
    are_counted = .true.
    call grow(uses, values_count + 1)
    do i = 1, values_count
      uses(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (has_list(code_of(v))) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            call count_use((operand(k)))
          end do
        else
          call count_use((x_of(v)))
          call count_use((y_of(v)))
        end if
        call count_use((z_of(v)))
        v = next_of(v)
      end do
      call count_use((end_value(sequence(i))))
    end do
  end subroutine count_uses

  subroutine count_use(v)
    integer, intent(in) :: v
    if (v > 0) uses(v) = uses(v) + 1
  end subroutine count_use

  ! The block b only asks for a phi, which is a constant on some ways: these lead directly to where b goes then
  subroutine pass_known(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: v, k, from, target
    v = first_of(b)
    if (v == 0 .or. v /= end_value(b)) return
    if (v /= last_of(b) .or. code_of(v) /= c_phi) return
    do k = before_first(b), before_first(b) + before_count(b) - 1
      if (dominates(b, before(k))) return            ! the first block of a loop
    end do
    if (.not. are_counted) call count_uses()
    if (uses(v) /= 1) return
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (.not. is_constant(operand(k))) cycle
      from = operand_from(k)
      target = to_1(b)
      if (n_of(operand(k)) == 0) target = to_2(b)
      if (.not. comes_before(from, b) .or. target == b) cycle
      if (comes_before(from, target)) cycle          ! its phis could need two operands from one block
      call add_from(target, b, from)
      call replace_successor(from, b, target)
      call add_edge(from, target)
      is_changed = .true.
    end do
  end subroutine pass_known

  ! Each way to b ends with a store to the same place: one store in b, and a phi takes what it stores
  subroutine join_stores(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: k, p, v, w, count, first, place, x, y, z
    count = before_count(b)
    if (count < 2 .or. count > most_ways) return
    do k = 1, count
      p = before(before_first(b) + k - 1)
      if (end_kind(p) /= e_jump .or. dominates(b, p)) return
      v = last_store(p)
      if (v == 0) return
      if (k == 1) first = v
      if (type_of(v) /= type_of(first) .or. n_of(v) /= n_of(first) .or. scale_of(v) /= scale_of(first)) return
      if (type_of(final_value(y_of(v))) /= type_of(final_value(y_of(first)))) return
      if (.not. is_same_tree((x_of(v)), (x_of(first)), 1)) return
      if (.not. is_same_tree((index_of(v)), (index_of(first)), 1)) return
      store_of(k) = v
    end do
    place = first_of(b)
    do while (place > 0)
      if (code_of(place) /= c_phi) exit
      place = next_of(place)
    end do
    x = tree_at((x_of(first)), b, place)
    z = tree_at((index_of(first)), b, place)
    y = new_operands(count)
    do k = 1, count
      w = final_value(y_of(store_of(k)))
      operand(y + k - 1) = w
      operand_from(y + k - 1) = before(before_first(b) + k - 1)
    end do
    y = make_value(c_phi, type_of(final_value(y_of(first))), y, count, 0_int64)
    call link_first(b, y)
    w = make_value(o_store, (type_of(first)), x, y, (n_of(first)))
    index_of(w) = z
    scale_of(w) = scale_of(first)
    a_of(w) = a_of(first)
    fact_of(w) = fact_of(first)
    call link_at(w, b, place)
    do k = 1, count
      call unlink((store_of(k)))
    end do
    is_changed = .true.
  end subroutine join_stores

  function last_store(p) result(v)                   ! only calculations follow. 0: none
    integer, intent(in) :: p
    integer :: v
    v = last_of(p)
    do while (v > 0)
      if (code_of(v) == o_store) exit
      if (.not. is_pure(code_of(v))) then
        v = 0
        return
      end if
      v = before_of(v)
    end do
    if (v == 0) return
    if (lanes_of(v) /= 0 .or. z_of(v) /= 0) v = 0
  end function last_store

  recursive function is_same_tree(a, b, depth) result(answer)            ! the same calculation from the same values
    integer, intent(in) :: a, b, depth
    logical :: answer
    integer :: v, w
    v = 0
    w = 0
    if (a > 0) v = final_value(a)
    if (b > 0) w = final_value(b)
    answer = v == w
    if (answer .or. v == 0 .or. w == 0 .or. depth > deepest_tree) return
    if (code_of(v) /= code_of(w) .or. type_of(v) /= type_of(w) .or. n_of(v) /= n_of(w) .or. a_of(v) /= a_of(w)) return
    if (lanes_of(v) /= 0 .or. lanes_of(w) /= 0) return
    if (.not. is_pure(code_of(v))) return
    answer = is_same_tree((x_of(v)), (x_of(w)), depth + 1)
    if (answer) answer = is_same_tree((y_of(v)), (y_of(w)), depth + 1)
    if (answer) answer = is_same_tree((z_of(v)), (z_of(w)), depth + 1)
  end function is_same_tree

  recursive function tree_at(a, b, place) result(w)            ! a in front of place in block b
    integer, intent(in) :: a, b, place
    integer :: w, v, x, y, z
    w = 0
    if (a == 0) return
    v = final_value(a)
    w = v
    if (block_of(v) /= b .and. dominates((block_of(v)), b)) return
    x = tree_at((x_of(v)), b, place)
    y = tree_at((y_of(v)), b, place)
    z = tree_at((z_of(v)), b, place)
    w = make_value((code_of(v)), (type_of(v)), x, y, (n_of(v)))
    z_of(w) = z
    a_of(w) = a_of(v)
    fact_of(w) = fact_of(v)
    call link_at(w, b, place)
  end function tree_at

  subroutine link_at(v, b, place)                    ! place: 0 for the end of b
    integer, intent(in) :: v, b, place
    if (place == 0) call link_last(b, v)
    if (place > 0) call link_before(v, place)
  end subroutine link_at

  ! if (c) x = y without anything else: both values are calculated and one of them is chosen
  subroutine choose_values(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: first, second, behind, v, w, next, count, one, other
    first = to_1(b)
    second = to_2(b)
    if (first == second) return
    behind = 0
    if (is_way(first, b)) behind = to_1(first)
    if (is_way(second, b)) then
      if (behind == 0) behind = to_1(second)
      if (behind /= to_1(second)) behind = second
    end if
    if (behind == 0 .or. behind == b) return
    if (.not. is_way(first, b) .and. first /= behind) return
    if (.not. is_way(second, b) .and. second /= behind) return
    if (first == behind .and. second == behind .or. before_count(behind) < 2) return
    count = 0
    v = first_of(behind)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      count = count + 1
      if (count > most_chosen) return
      if (type_is_real(type_of(v))) then
        call find_ways(v, b, first, second, behind, one, other)
        if (.not. is_real_choice((type_of(v)), (end_value(b)), one, other)) return
        if (comes_from(one, v) .or. comes_from(other, v)) return
      end if
      v = next_of(v)
    end do
    if (count == 0) return
    if (first /= behind) call move_values(first, b)
    if (second /= behind) call move_values(second, b)
    v = first_of(behind)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      next = next_of(v)
      call find_ways(v, b, first, second, behind, one, other)
      w = make_value(c_select, type_of(v), one, other, 0_int64)
      z_of(w) = end_value(b)
      call link_last(b, w)
      if (y_of(v) > 2) then
        call take_way(v, b, first, second, behind, w)
      else
        same_as(v) = w
        call unlink(v)
      end if
      v = next
    end do
    end_kind(b) = e_jump
    end_value(b) = 0
    to_1(b) = behind
    to_2(b) = 0
    is_changed = .true.
  end subroutine choose_values

  subroutine find_ways(v, b, first, second, behind, one, other)      ! what the phi v gets from b by way of first and of second
    integer, intent(in) :: v, b, first, second, behind
    integer, intent(out) :: one, other
    integer :: k
    one = 0
    other = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (operand_from(k) == first .and. first /= behind .or. operand_from(k) == b .and. first == behind) &
        one = final_value(operand(k))
      if (operand_from(k) == second .and. second /= behind .or. operand_from(k) == b .and. second == behind) &
        other = final_value(operand(k))
    end do
  end subroutine find_ways

  subroutine take_way(v, b, first, second, behind, w)          ! one operand of the phi v from b in place of two
    integer, intent(in) :: v, b, first, second, behind, w
    integer :: k, from, count, old
    old = x_of(v)
    count = 0
    do k = old, old + y_of(v) - 1
      from = operand_from(k)
      if (from == b .or. from == first .and. first /= behind .or. from == second .and. second /= behind) cycle
      operand(old + count) = operand(k)
      operand_from(old + count) = from
      count = count + 1
    end do
    operand(old + count) = w
    operand_from(old + count) = b
    y_of(v) = count + 1
  end subroutine take_way

  ! x is what v was in the round before: a guess of the branch lets the next round begin at once, a choice has to wait
  function comes_from(x, v) result(answer)
    integer, intent(in) :: x, v
    logical :: answer
    integer :: k
    answer = .false.
    if (code_of(x) /= c_phi) return
    do k = x_of(x), x_of(x) + y_of(x) - 1
      if (final_value(operand(k)) == v) answer = .true.
    end do
  end function comes_from

  ! There is an instruction for it: x86-64 only has the smaller or larger one of the two numbers that c compares
  function is_real_choice(type, c, one, other) result(answer)
    integer, intent(in) :: type, c, one, other
    logical :: answer
    answer = .false.
    if (type /= t_f32 .and. type /= t_f64) return
    answer = is_arm64
    if (code_of(c) /= o_less .and. code_of(c) /= o_greater .or. answer) return
    if (a_of(c) /= type) return
    answer = one == x_of(c) .and. other == y_of(c) .or. one == y_of(c) .and. other == x_of(c)
  end function is_real_choice

  ! if (c) x = a%y; else x = a%z: the address is chosen, so that the way down a tree needs no guess
  subroutine choose_place(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: first, second, behind, one, other, v, k, at_first, at_second, x_1, x_2, place_1, place_2, choice, w
    first = to_1(b)
    second = to_2(b)
    if (first == second) return
    one = only_load(first, b)
    if (one == 0) return
    other = only_load(second, b)
    if (other == 0) return
    behind = to_1(first)
    if (behind /= to_1(second) .or. behind == first .or. behind == second) return
    if (final_value(x_of(one)) /= final_value(x_of(other)) .or. type_of(one) /= type_of(other) .or. n_of(one) == n_of(other)) return
    v = first_of(behind)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      at_first = place_from(v, first)
      at_second = place_from(v, second)
      x_1 = final_value(operand(at_first))
      x_2 = final_value(operand(at_second))
      if (x_1 /= one .or. x_2 /= other) then
        if (x_1 /= x_2 .or. x_1 == one) return
      end if
      v = next_of(v)
    end do
    if (is_in_used_object(one, b) .and. is_in_used_object(other, b)) then
      place_1 = load_behind(b, one)                  ! both loads can begin before the condition is known
      place_2 = load_behind(b, other)
      w = make_value(c_select, (type_of(one)), place_1, place_2, 0_int64)
      z_of(w) = end_value(b)
    else
      place_1 = place_behind(b, (x_of(one)), (n_of(one)))
      place_2 = place_behind(b, (x_of(other)), (n_of(other)))
      choice = make_value(c_select, t_i64, place_1, place_2, 0_int64)
      z_of(choice) = end_value(b)
      call link_last(b, choice)
      w = make_value(o_load, (type_of(one)), choice, 0, 0_int64)
    end if
    call link_last(b, w)
    v = first_of(behind)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      k = place_from(v, first)
      if (final_value(operand(k)) == one) operand(k) = w
      operand_from(k) = b
      v = next_of(v)
    end do
    end_kind(b) = e_jump
    end_value(b) = 0
    to_1(b) = behind
    to_2(b) = 0
    is_changed = .true.
  end subroutine choose_place

  function only_load(p, b) result(w)                 ! of a whole number, in a block behind b alone. 0: there is more or less
    integer, intent(in) :: p, b
    integer :: w, v
    w = 0
    if (p == b .or. end_kind(p) /= e_jump .or. before_count(p) /= 1) return
    v = first_of(p)
    do while (v > 0)
      if (code_of(v) == o_load .and. w == 0) then
        if (index_of(v) > 0 .or. lanes_of(v) > 0 .or. type_is_real(type_of(v))) return
        w = v
      else if (code_of(v) /= o_constant) then
        w = 0
        return
      end if
      v = next_of(v)
    end do
  end function only_load

  function place_from(v, p) result(k)
    integer, intent(in) :: v, p
    integer :: k, i
    k = x_of(v)
    do i = x_of(v), x_of(v) + y_of(v) - 1
      if (operand_from(i) == p) k = i
    end do
  end function place_from

  function load_behind(b, v) result(w)               ! the load v once more at the end of b
    integer, intent(in) :: b, v
    integer :: w
    w = make_value(o_load, (type_of(v)), (x_of(v)), 0, (n_of(v)))
    fact_of(w) = fact_of(v)
    call link_last(b, w)
  end function load_behind

  function place_behind(b, x, n) result(w)           ! the address x + n at the end of b
    integer, intent(in) :: b, x
    integer(int64), intent(in) :: n
    integer :: w, c
    w = x
    if (n == 0) return
    c = make_value(o_constant, t_i64, 0, 0, n)
    call link_last(b, c)
    w = make_value(o_add, t_i64, x, c, 0_int64)
    call link_last(b, w)
  end function place_behind

  function is_way(p, b) result(answer)               ! from b alone, with little to calculate
    integer, intent(in) :: p, b
    logical :: answer
    integer :: v, count, code
    answer = .false.
    if (p == b .or. end_kind(p) /= e_jump .or. before_count(p) /= 1) return
    if (before(before_first(p)) /= b) return
    count = 0
    v = first_of(p)
    do while (v > 0)
      code = code_of(v)
      if (code /= o_constant .and. code /= o_local .and. code /= o_parameter) then
        if (.not. is_pure(code) .or. code == o_divide .or. code == o_remainder) return
        if (type_is_real(type_of(v)) .and. code /= c_bits) return
        count = count + 1
        if (code == o_multiply .or. count > most_moved) return
      end if
      v = next_of(v)
    end do
    answer = .true.
  end function is_way

  subroutine move_values(p, b)
    integer, intent(in) :: p, b
    integer :: v, next
    v = first_of(p)
    do while (v > 0)
      next = next_of(v)
      call unlink(v)
      call link_last(b, v)
      v = next
    end do
  end subroutine move_values

end module branches
