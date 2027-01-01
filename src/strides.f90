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
    do i = 1, reached_count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (front_of(h) > 0) call share_factor(h, is_changed)
    end do
  end subroutine count_in_strides

  subroutine give_counter(v, h, with_constants, is_changed)
    integer, intent(in) :: v, h
    logical, intent(in) :: with_constants
    logical, intent(inout) :: is_changed
    integer :: x, y, k, start, step, by, back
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
    if (is_constant(y)) then
      if (.not. is_constant(by)) return              ! see share_factor
      if (.not. with_constants .or. abs(n_of(y)) <= 8 .or. .not. is_short(n_of(y)*n_of(by))) return
    end if
    call make_counter(v, y, h, start, step, by, back)
    is_changed = .true.
  end subroutine give_counter

  subroutine make_counter(v, y, h, start, step, by, back)        ! step: what follows the counter in the block back
    integer, intent(in) :: v, y, h, start, step, by, back
    integer :: first, first_by, new_by, k, w, new, type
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
  end subroutine make_counter

  function is_multiple(v, p) result(answer)
    integer, intent(in) :: v, p
    logical :: answer
    answer = .false.
    if (code_of(v) /= o_multiply .or. lanes_of(v) /= 0) return
    answer = final_value(x_of(v)) == p .and. is_constant(final_value(y_of(v)))
  end function is_multiple

  function common_factor(p, h) result(factor)
    integer, intent(in) :: p, h
    integer(int64) :: factor, other, rest
    integer :: i, v
    factor = 0
    do i = 1, reached_count
      if (loop_head(sequence(i)) /= h) cycle
      v = first_of(sequence(i))
      do while (v > 0)
        if (is_multiple(v, p)) then
          other = abs(n_of(final_value(y_of(v))))
          do while (other /= 0)
            rest = mod(factor, other)
            factor = other
            other = rest
          end do
        end if
        v = next_of(v)
      end do
    end do
  end function common_factor

  ! The constants by which a counter with a step from run time is multiplied have a common factor, such as the bytes of an element in
  ! w(k*n), w(2*k*n), w(3*k*n). One counter with this factor serves all, if no address can multiply by it
  subroutine share_factor(h, is_changed)
    integer, intent(in) :: h
    logical, intent(inout) :: is_changed
    integer :: p, next, v, k, step, by, w, back, start
    integer(int64) :: factor
    p = first_of(h)
    do while (p > 0)
      next = next_of(p)
      if (code_of(p) /= c_phi) return
      if ((type_of(p) == t_i64 .or. type_of(p) == t_u64) .and. y_of(p) == 2) then
        k = x_of(p)
        if (operand_from(k) /= front_of(h)) k = k + 1
        start = final_value(operand(k))
        k = 2*x_of(p) + 1 - k
        back = operand_from(k)
        step = final_value(operand(k))
        by = 0
        if (code_of(step) == o_add) then
          if (final_value(x_of(step)) == p) by = final_value(y_of(step))
        end if
        factor = 0
        if (by > 0) then
          if (is_outside(by, h) .and. .not. is_constant(by)) factor = common_factor(p, h)
        end if
        if (factor > 8) then
          w = make_value(o_constant, (type_of(p)), 0, 0, factor)
          call link_before(w, step)
          v = make_value(o_multiply, (type_of(p)), p, w, 0_int64)
          call link_before(v, step)
          call make_counter(v, w, h, start, step, by, back)
          call divide_factors(p, (same_as(v)), factor, h)
          is_changed = .true.
        end if
      end if
      p = next
    end do
  end subroutine share_factor

  subroutine divide_factors(p, w, factor, h)         ! w = p*factor
    integer, intent(in) :: p, w, h
    integer(int64), intent(in) :: factor
    integer :: i, v, next, c
    do i = 1, reached_count
      if (loop_head(sequence(i)) /= h) cycle
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (is_multiple(v, p)) then
          c = final_value(y_of(v))
          if (n_of(c) == factor) then
            same_as(v) = w
            call unlink(v)
          else
            c = make_value(o_constant, (type_of(v)), 0, 0, n_of(c)/factor)
            call link_before(c, v)
            x_of(v) = w
            y_of(v) = c
          end if
        end if
        v = next
      end do
    end do
  end subroutine divide_factors

  function in_front(x, type, h) result(w)            ! constants stand in the block that needs them
    integer, intent(in) :: x, type, h
    integer :: w
    w = x
    if (.not. is_constant(x)) return
    w = make_value(o_constant, type, 0, 0, n_of(x))
    call link_last(front_of(h), w)
  end function in_front

end module strides
