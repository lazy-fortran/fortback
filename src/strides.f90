! The product of a counter and a number that is only known at run time, such as the distance of two elements of an array section,
! becomes a counter of its own that grows by this number. So does the product with a constant
! that no address can multiply by itself.
module strides
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: t_i64, t_u64, o_constant, o_add, o_multiply
  use values, only: code_of, type_of, lanes_of, x_of, y_of, n_of, block_of, first_of, next_of, same_as, operand, operand_from, &
                    make_value, link_first, link_last, link_before, unlink, new_operands, is_constant, is_short, &
                    resolve, final_value, c_phi
  use edges, only: sequence, reached_count, loop_head
  use loops, only: front_of, is_outside
  implicit none
  private
  public :: count_in_strides

contains

  subroutine count_in_strides(with_constants, is_changed)      ! fronts of loops are known
    logical, intent(in) :: with_constants
    logical, intent(out) :: is_changed
    integer :: i, h, v, next
    is_changed = .false.
    do i = 1, reached_count
      h = loop_head(sequence(i))
      if (h == 0) cycle
      if (front_of(h) == 0) cycle
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (code_of(v) == o_multiply .and. (type_of(v) == t_i64 .or. type_of(v) == t_u64) .and. lanes_of(v) == 0) then
          call resolve(v)
          call give_counter(v, h, with_constants, is_changed)
        end if
        v = next
      end do
    end do
  end subroutine count_in_strides

  subroutine give_counter(v, h, with_constants, is_changed)
    integer, intent(in) :: v, h
    logical, intent(in) :: with_constants
    logical, intent(inout) :: is_changed
    integer :: x, y, k, start, step, by, first, first_by, new_by, w, back, new, type
    x = x_of(v)
    y = y_of(v)
    if (code_of(x) /= c_phi) then
      x = y_of(v)
      y = x_of(v)
    end if
    if (code_of(x) /= c_phi .or. block_of(x) /= h) return
    if (y_of(x) /= 2 .or. .not. is_outside(y, h)) return
    k = x_of(x)
    if (operand_from(k) /= front_of(h)) k = k + 1
    if (operand_from(k) /= front_of(h)) return
    start = final_value(operand(k))
    k = 2*x_of(x) + 1 - k
    back = operand_from(k)
    step = final_value(operand(k))
    if (code_of(step) /= o_add) return
    if (final_value(x_of(step)) /= x) return
    by = final_value(y_of(step))
    if (.not. is_outside(by, h)) return
    if (is_constant(by) .and. is_constant(y)) then
      if (.not. with_constants .or. abs(n_of(y)) <= 8 .or. .not. is_short(n_of(y)*n_of(by))) return
    end if
    type = type_of(v)
    first = make_value(o_multiply, type, start, in_front(y, type, h), 0_int64)
    call link_last(front_of(h), first)
    first_by = in_front(by, type, h)
    new_by = make_value(o_multiply, type, first_by, in_front(y, type, h), 0_int64)
    call link_last(front_of(h), new_by)
    k = new_operands(2)
    w = make_value(c_phi, type, k, 2, 0_int64)
    new = make_value(o_add, type, w, new_by, 0_int64)
    call link_before(new, step)
    operand(k) = first
    operand_from(k) = front_of(h)
    operand(k + 1) = new
    operand_from(k + 1) = back
    call link_first(h, w)
    same_as(v) = w
    call unlink(v)
    is_changed = .true.
  end subroutine give_counter

  function in_front(x, type, h) result(w)            ! constants stand in the block that needs them
    integer, intent(in) :: x, type, h
    integer :: w
    w = x
    if (.not. is_constant(x)) return
    w = make_value(o_constant, type, 0, 0, n_of(x))
    call link_last(front_of(h), w)
  end function in_front

end module strides
