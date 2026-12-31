! Two results of long calculations, of which bits choose one: x ^ ((x ^ y) & -(n & 1)). Loops with lanes need both. A single number
! takes a branch to one of the two calculations, because a processor that guesses the way does not wait for the choice.
module two_results
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, t_i32, t_f64, o_constant, o_and, o_xor, o_negate, o_equal, o_not_equal, o_greater_equal
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, a_of, lanes_of, index_of, block_of, next_of, &
                    before_of, first_of, end_kind, end_value, end_type, to_1, to_2, order, order_count, operand, operand_from, &
                    has_list, make_value, new_block, new_operands, link_first, link_last, link_before, unlink, &
                    resolve, final_value, is_pure, is_constant, grow, &
                    c_phi, c_bits, c_rare, rare_used, e_none, e_jump, e_branch, e_switch
  use edges, only: sequence, reached_count, successors, successor, rename_before, find_blocks_before, find_dominators
  implicit none
  private
  public :: part_results, repeat_conditions

  integer, parameter :: most = 100, least_alone = 6
  integer :: choices(most), choice_count
  integer, allocatable :: uses(:), taken(:)          ! all uses, and those by operations that only one of the results needs
  integer, allocatable :: belongs_to(:)              ! 1 or 2: only the first or the second result needs it, -1: both
  integer :: condition, one, other                   ! of the choice in question: one if the condition is not 0
  integer :: between(5)                              ! what v = x ^ ((x ^ y) & -condition) makes of them
  !$omp threadprivate(choices, choice_count, uses, taken, belongs_to, condition, one, other, between)

contains

  subroutine part_results(is_changed)
    logical, intent(out) :: is_changed
    integer :: i, v
    logical :: is_found
    is_changed = .false.
    choice_count = 0
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == o_xor .and. choice_count < most) then
          call match(v, is_found)
          if (is_found) then
            choice_count = choice_count + 1
            choices(choice_count) = v
          end if
        end if
        v = next_of(v)
      end do
    end do
    if (choice_count == 0) return
    call count_uses()
    do i = choice_count, 1, -1                       ! from the last, so that the blocks of the others stay
      call part((choices(i)), is_changed)
    end do
    if (is_changed) call find_dominators()
  end subroutine part_results

  ! Several rare cases with one condition compare again, because the flags of the processor do not last
  subroutine repeat_conditions()
    integer :: i, v, w, c
    if (.not. rare_used) return
    call count_uses()
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        c = z_of(v)
        if (code_of(v) == c_rare .and. lanes_of(v) == 0 .and. c > 0) then
          if (uses(c) > 1 .and. code_of(c) >= o_equal .and. code_of(c) <= o_greater_equal) then
            w = make_value((code_of(c)), (type_of(c)), (x_of(c)), (y_of(c)), 0_int64)
            a_of(w) = a_of(c)
            call link_before(w, v)
            z_of(v) = w
            uses(c) = uses(c) - 1
          end if
        end if
        v = next_of(v)
      end do
    end do
  end subroutine repeat_conditions

  subroutine match(v, is_found)
    integer, intent(in) :: v
    logical, intent(out) :: is_found
    is_found = .false.
    if (lanes_of(v) /= 0) return
    call match_in_order((final_value(x_of(v))), (final_value(y_of(v))), is_found)
    if (.not. is_found) call match_in_order((final_value(y_of(v))), (final_value(x_of(v))), is_found)
  end subroutine match

  subroutine match_in_order(x, masked, is_found)
    integer, intent(in) :: x, masked
    logical, intent(out) :: is_found
    integer :: difference, mask, y
    is_found = .false.
    if (code_of(x) /= c_bits .or. code_of(masked) /= o_and) return
    difference = final_value(x_of(masked))
    mask = final_value(y_of(masked))
    if (code_of(mask) == o_xor) then
      y = mask
      mask = difference
      difference = y
    end if
    if (code_of(difference) /= o_xor .or. code_of(mask) /= o_negate) return
    y = final_value(x_of(difference))
    if (y == x) y = final_value(y_of(difference))
    if (final_value(x_of(difference)) /= x .and. final_value(y_of(difference)) /= x) return
    if (code_of(y) /= c_bits) return
    condition = final_value(x_of(mask))
    if (code_of(condition) /= o_and) return
    if (.not. is_constant(final_value(y_of(condition)))) return
    if (n_of(final_value(y_of(condition))) /= 1) return
    one = final_value(x_of(y))
    other = final_value(x_of(x))
    if (type_of(one) /= t_f64 .or. type_of(other) /= t_f64) return
    between(1) = masked
    between(2) = mask
    between(3) = difference
    between(4) = y
    between(5) = x
    is_found = .true.
  end subroutine match_in_order

  subroutine count_uses()
    integer :: i, v, k
    call grow(uses, values_count + 1)
    call grow(belongs_to, values_count + 1)
    call grow(taken, values_count + 1)
    do i = 1, values_count
      uses(i) = 0
      belongs_to(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call resolve(v)
        if (has_list(code_of(v))) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            call count_use((final_value(operand(k))))
          end do
        else
          call count_use((x_of(v)))
          call count_use((y_of(v)))
          call count_use((index_of(v)))
        end if
        call count_use((z_of(v)))
        v = next_of(v)
      end do
      if (end_value(sequence(i)) > 0) call count_use((final_value(end_value(sequence(i)))))
    end do
  end subroutine count_uses

  subroutine count_use(v)
    integer, intent(in) :: v
    if (v > 0) uses(v) = uses(v) + 1
  end subroutine count_use

  subroutine part(v, is_changed)
    integer, intent(in) :: v
    logical, intent(inout) :: is_changed
    integer :: b, w, next, k, phi, zero, question, left, right, behind, count_1, count_2
    logical :: is_found
    call match(v, is_found)
    if (.not. is_found) return
    b = block_of(v)
    if (block_of(one) /= b .or. block_of(other) /= b) return
    call find_alone(b, v, count_1, count_2)
    if (count_1 < least_alone .or. count_2 < least_alone) return
    do k = 1, 5
      call unlink((between(k)))
    end do
    left = new_block()
    right = new_block()
    behind = new_block()
    w = first_of(b)
    do while (w > 0)
      next = next_of(w)
      if (w == v) exit
      if (belongs_to(w) > 0) then
        call unlink(w)
        if (belongs_to(w) == 1) call link_last(left, w)
        if (belongs_to(w) == 2) call link_last(right, w)
      end if
      w = next
    end do
    do while (w > 0)
      next = next_of(w)
      call unlink(w)
      call link_last(behind, w)
      w = next
    end do
    k = new_operands(2)
    operand(k) = one
    operand_from(k) = left
    operand(k + 1) = other
    operand_from(k + 1) = right
    phi = make_value(c_phi, t_f64, k, 2, 0_int64)
    call link_first(behind, phi)
    code_of(v) = c_bits
    x_of(v) = phi
    y_of(v) = 0
    a_of(v) = t_f64
    end_kind(behind) = end_kind(b)
    end_value(behind) = end_value(b)
    end_type(behind) = end_type(b)
    to_1(behind) = to_1(b)
    to_2(behind) = to_2(b)
    do k = 1, successors(behind)
      call rename_before((successor(behind, k)), b, behind)
    end do
    zero = make_value(o_constant, type_of(condition), 0, 0, 0_int64)
    call link_last(b, zero)
    question = make_value(o_not_equal, t_i32, condition, zero, 0_int64)
    a_of(question) = type_of(condition)
    call link_last(b, question)
    end_kind(b) = e_branch
    end_value(b) = question
    to_1(b) = left
    to_2(b) = right
    end_kind(left) = e_jump
    to_1(left) = behind
    end_kind(right) = e_jump
    to_1(right) = behind
    call put_in_order(b, left, right, behind)
    call find_blocks_before()
    call grow(uses, values_count + 1)
    call grow(belongs_to, values_count + 1)
    call grow(taken, values_count + 1)
    is_changed = .true.
  end subroutine part

  subroutine put_in_order(b, left, right, behind)
    integer, intent(in) :: b, left, right, behind
    integer :: i
    call grow(order, order_count + 3)
    i = order_count
    do while (order(i) /= b)
      order(i + 3) = order(i)
      i = i - 1
    end do
    order(i + 1) = left
    order(i + 2) = right
    order(i + 3) = behind
    order_count = order_count + 3
  end subroutine put_in_order

  subroutine find_alone(b, v, count_1, count_2)      ! finds belongs_to in front of v, and how many each result has
    integer, intent(in) :: b, v
    integer, intent(out) :: count_1, count_2
    integer :: w, k, side
    count_1 = 0
    count_2 = 0
    do k = 1, 5
      if (block_of(between(k)) /= b .or. uses(between(k)) > 2) return
      if (uses(between(k)) == 2 .and. k < 5) return
    end do
    w = v
    do while (w > 0)
      belongs_to(w) = 0
      taken(w) = 0
      w = before_of(w)
    end do
    call take(one, b, 1)
    call take(other, b, 2)
    w = before_of(v)
    do while (w > 0)
      if (belongs_to(w) < 0 .or. taken(w) /= uses(w)) belongs_to(w) = 0
      side = belongs_to(w)
      if (side > 0) then
        if (side == 1) count_1 = count_1 + 1
        if (side == 2) count_2 = count_2 + 1
        call take((x_of(w)), b, side)
        call take((y_of(w)), b, side)
        call take((z_of(w)), b, side)
      end if
      w = before_of(w)
    end do
  end subroutine find_alone

  subroutine take(w, b, side)
    integer, intent(in) :: w, b, side
    if (w == 0) return
    if (block_of(w) /= b .or. .not. is_pure(code_of(w))) return
    if (belongs_to(w) == 0) belongs_to(w) = side
    if (belongs_to(w) /= side) belongs_to(w) = -1
    taken(w) = taken(w) + 1
  end subroutine take

end module two_results
