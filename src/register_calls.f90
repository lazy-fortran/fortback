! Functions with a form for one number get it in a register and not on the stack, two functions of the same number one call.
module register_calls
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_u64, t_none, o_call, o_load, o_parameter
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, a_of, n_of, block_of, operand, make_value, link_before, &
                    index_of, lanes_of, next_of, first_of, end_value, order_count, returns_twice, unlink, &
                    final_value, order, link_first, c_given, c_wide_call, c_second, wide_form, m_pure, stands_before, replace
  use operands, only: places_in, operand_at, resolve_all
  use edges, only: dominates, before_count
  use processor, only: register_arguments
  implicit none
  private
  public :: call_in_registers, join_functions, take_from_registers, take_arguments
  logical, public :: is_at_home(register_arguments)  ! the procedure needs parameter k - 1 in the memory that its caller keeps for it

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
          w = make_value(c_given, (type_of(v)), 0, 0, 0_int64)
          a_of(w) = k
          call link_first((order(1)), w)
        end if
        if (type_of(v) /= type_of(w) .or. .not. type_is_real(type_of(v)) .or. a_of(v) /= 0 .or. n_of(v) /= 0) fits = .false.
        call replace(v, w)
      end do
    end do
  end subroutine take_from_registers

  ! The first parameters are values from the start on. All of them stay in memory if anything but loads uses the address of one, since
  ! a procedure can look for the others behind it
  subroutine take_arguments()
    integer :: i, k, v, next
    integer :: taken(4*register_arguments)           ! for each parameter and type: the value
    logical :: is_changed, is_plain
    is_plain = has_plain_parameters()
    do k = 1, register_arguments
      is_at_home(k) = .not. is_plain
    end do
    if (.not. is_plain) return
    do k = 1, 4*register_arguments
      taken(k) = 0
    end do
    is_changed = .false.
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        next = next_of(v)
        if (code_of(v) == o_load) then
          if (code_of(x_of(v)) == o_parameter) then
            if (a_of(x_of(v)) < register_arguments) call take_argument(v, taken, is_changed)
          end if
        end if
        v = next
      end do
    end do
    if (is_changed) call resolve_all()
  end subroutine take_arguments

  subroutine take_argument(v, taken, is_changed)     ! v: a load
    integer, intent(in) :: v
    integer, intent(inout) :: taken(:)
    logical, intent(inout) :: is_changed
    integer :: k, place
    k = a_of(x_of(v))
    place = 4*k + 1                                  ! for 4 and 8 bytes, whole and real
    if (type_bytes(type_of(v)) == 8) place = place + 1
    if (type_is_real(type_of(v))) place = place + 2
    if (type_bytes(type_of(v)) < 4 .or. a_of(v) /= 0 .or. z_of(v) /= 0 .or. lanes_of(v) > 0 .or. &
        n_of(v) + n_of(x_of(v)) /= 0) then
      is_at_home(k + 1) = .true.
      return
    end if
    if (taken(place) > 0) then
      call replace(v, (taken(place)))
      is_changed = .true.
      return
    end if
    taken(place) = v
    call unlink(v)
    call link_first((order(1)), v)
    code_of(v) = c_given
    x_of(v) = 0
    a_of(v) = k
    n_of(v) = 1
  end subroutine take_argument

  function has_plain_parameters() result(answer)     ! nothing but loads uses their places
    logical :: answer
    integer :: i, k, v
    answer = .false.
    if (returns_twice .or. before_count(order(1)) > 0) return
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        do k = 1, places_in(v)
          if (is_place((operand_at(v, k))) .and. (k > 1 .or. code_of(v) /= o_load)) return
        end do
        if (code_of(v) == o_load) then
          if (is_place((x_of(v))) .and. index_of(v) /= 0) return
        end if
        v = next_of(v)
      end do
      if (is_place((end_value(order(i))))) return
    end do
    answer = .true.
  end function has_plain_parameters

  function is_place(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (v > 0) answer = code_of(v) == o_parameter
  end function is_place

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
        call replace(v, both)
        call replace(w, second)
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
