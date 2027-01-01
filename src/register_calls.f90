! Functions with a form for one number get it in a register and not on the stack, two functions of the same number one call.
module register_calls
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, t_u64, t_none, o_call, o_load, o_parameter
  use values, only: values_count, code_of, type_of, x_of, y_of, a_of, n_of, block_of, operand, make_value, link_before, unlink, &
                    same_as, final_value, first_of, order, link_first, c_given, c_wide_call, c_second, wide_form, m_pure, &
                        stands_before
  use edges, only: dominates
  implicit none
  private
  public :: call_in_registers, join_functions, take_from_registers

contains

  subroutine call_in_registers(is_changed)           ! functions with a form for one number get it there and not on the stack
    logical, intent(out) :: is_changed
    integer :: v, x, y
    is_changed = .false.
    do v = 1, values_count
      if (code_of(v) /= o_call .or. block_of(v) == 0) cycle
      if (n_of(v) /= m_pure .or. y_of(v) > 2) cycle
      if (wide_form((a_of(v)), 1) == 0) cycle
      x = final_value(operand(x_of(v) + y_of(v) - 1))          ! the last operand is the first argument
      y = 0
      if (y_of(v) == 2) y = final_value(operand(x_of(v)))
      if (type_of(x) /= type_of(v) .or. .not. type_is_real(type_of(v))) cycle
      code_of(v) = c_wide_call
      is_changed = .true.
      a_of(v) = wide_form((a_of(v)), 1)
      n_of(v) = 0
      x_of(v) = x
      y_of(v) = y
    end do
  end subroutine call_in_registers

  ! The procedure has its parameters in the lowest lanes of xmm0 and xmm1, as the functions above. The second one is taken first, as
  ! its register can be that of the first one afterwards. fits: no other use of the parameters
  subroutine take_from_registers(fits)
    logical, intent(out) :: fits
    integer :: v, k, w, last
    fits = .true.
    last = values_count
    do k = 0, 1
      w = 0
      do v = 1, last
        if (code_of(v) /= o_load .or. block_of(v) == 0) cycle
        if (code_of(final_value(x_of(v))) /= o_parameter) cycle
        if (a_of(final_value(x_of(v))) /= k) cycle
        if (w == 0) then
          w = make_value(c_given, (type_of(v)), 0, 0, int(k, int64))
          a_of(w) = k
          call link_first((order(1)), w)
        end if
        if (type_of(v) /= type_of(w) .or. .not. type_is_real(type_of(v)) .or. a_of(v) /= 0 .or. n_of(v) /= 0) fits = .false.
        same_as(v) = w
        call unlink(v)
      end do
    end do
  end subroutine take_from_registers

  ! Two functions of the same number that one call gives, such as sin and cos. The call stands where the first of them stood
  subroutine join_functions(is_changed)
    logical, intent(out) :: is_changed
    integer, parameter :: most = 200
    integer :: found, call_of(most), i, k, v, w, first, second, both, other
    is_changed = .false.
    found = 0
    do v = 1, values_count
      if (code_of(v) /= o_call .or. block_of(v) == 0) cycle
      if (n_of(v) /= m_pure .or. y_of(v) /= 1 .or. found == most) cycle
      if (.not. type_is_real(type_of(v)) .or. type_of(operand(x_of(v))) /= type_of(v)) cycle
      if (wide_form((a_of(v)), -1) == 0 .and. wide_form((a_of(v)), -2) == 0) cycle
      found = found + 1
      call_of(found) = v
    end do
    do i = 1, found
      v = call_of(i)
      do k = 1, found
        w = call_of(k)
        if (block_of(v) == 0 .or. block_of(w) == 0) cycle
        if (wide_form((a_of(v)), -1) == 0 .or. wide_form((a_of(v)), -1) /= wide_form((a_of(w)), -2)) cycle
        if (final_value(operand(x_of(v))) /= final_value(operand(x_of(w)))) cycle
        first = v
        other = w
        if (.not. is_known_at(v, w)) then
          if (.not. is_known_at(w, v)) cycle
          first = w
          other = v
        end if
        both = make_value(c_wide_call, (type_of(v)), final_value(operand(x_of(v))), 0, 0_int64)
        a_of(both) = wide_form((a_of(v)), -1)
        call link_before(both, first)
        second = make_value(c_second, (type_of(v)), both, 0, 0_int64)
        call link_before(second, first)
        same_as(v) = both
        same_as(w) = second
        call unlink(first)
        call unlink(other)
        is_changed = .true.
      end do
    end do
  end subroutine join_functions

  function is_known_at(a, b) result(answer)          ! value a at the place of value b
    integer, intent(in) :: a, b
    logical :: answer
    answer = stands_before(a, b)
    if (block_of(a) /= block_of(b)) answer = dominates((block_of(a)), (block_of(b)))
  end function is_known_at

end module register_calls
