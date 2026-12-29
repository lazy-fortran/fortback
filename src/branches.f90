! Branches that need no jump: a condition already known on one of the ways, and values chosen by a condition.
module branches
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, o_constant, o_local, o_parameter, o_divide, o_remainder, o_multiply
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, next_of, same_as, operand, &
                    operand_from, first_of, last_of, end_kind, end_value, to_1, to_2, has_list, make_value, link_last, unlink, &
                    is_pure, is_constant, grow, c_phi, c_select, e_jump, e_branch
  use edges, only: sequence, reached_count, before_first, before_count, before, dominates, comes_before, replace_successor, &
                   add_from, add_edge
  implicit none
  private
  public :: simplify_branches

  integer, allocatable :: uses(:)
  logical :: are_counted
  integer, parameter :: most_moved = 2, most_chosen = 2

contains

  subroutine simplify_branches(is_changed)           ! dominators are known. The blocks have to be tidied after a change
    logical, intent(out) :: is_changed
    integer :: i
    is_changed = .false.
    are_counted = .false.
    do i = 1, reached_count
      if (end_kind(sequence(i)) /= e_branch) cycle
      call pass_known(sequence(i), is_changed)
    end do
    if (is_changed) return
    do i = 1, reached_count
      if (end_kind(sequence(i)) /= e_branch) cycle
      call choose_values(sequence(i), is_changed)
    end do
  end subroutine simplify_branches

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

  ! if (c) x = y without anything else: both values are calculated and one of them is chosen
  subroutine choose_values(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: first, second, behind, v, w, next, k, count, one, other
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
    if (first == behind .and. second == behind .or. before_count(behind) /= 2) return
    count = 0
    v = first_of(behind)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      count = count + 1
      if (type_is_real(type_of(v)) .or. count > most_chosen) return
      v = next_of(v)
    end do
    if (count == 0) return
    if (first /= behind) call move_values(first, b)
    if (second /= behind) call move_values(second, b)
    v = first_of(behind)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      next = next_of(v)
      one = 0
      other = 0
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (operand_from(k) == first .and. first /= behind .or. operand_from(k) == b .and. first == behind) one = operand(k)
        if (operand_from(k) == second .and. second /= behind .or. operand_from(k) == b .and. second == behind) other = operand(k)
      end do
      w = make_value(c_select, type_of(v), one, other, 0_int64)
      z_of(w) = end_value(b)
      call link_last(b, w)
      same_as(v) = w
      call unlink(v)
      v = next
    end do
    end_kind(b) = e_jump
    end_value(b) = 0
    to_1(b) = behind
    to_2(b) = 0
    is_changed = .true.
  end subroutine choose_values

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
        if (.not. is_pure(code) .or. code == o_divide .or. code == o_remainder .or. type_is_real(type_of(v))) return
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
