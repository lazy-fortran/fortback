! A procedure that calls itself and then only returns begins again instead: the operands go to the memory of its parameters, which then
! become values, and the call becomes a jump. So the way down a list or a tree needs no stack.
module tail_calls
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_none, t_u64, o_parameter, o_local, o_load, o_store, o_call, o_convert
  use values, only: values_count, code_of, type_of, x_of, y_of, n_of, a_of, next_of, block_of, operand, operand_from, order, &
                    order_count, first_of, end_kind, end_value, to_1, to_2, final_value, make_value, new_block, &
                    link_last, unlink, grow, returns_twice, c_phi, e_jump, e_return
  use edges, only: sequence, reached_count
  use promotion, only: find_shared, is_shared, owner_of
  implicit none
  private
  public :: begin_again

contains

  subroutine begin_again(name, is_changed)           ! the blocks have to be tidied after a change
    integer, intent(in) :: name                      ! of the procedure
    logical, intent(out) :: is_changed
    integer :: i, b, v, first
    is_changed = .false.
    if (returns_twice) return
    first = 0
    do i = 1, reached_count
      b = sequence(i)
      v = tail_of(b, name)
      if (v == 0) cycle
      if (first == 0) then
        if (.not. owns_nothing_known()) return
      end if
      if (.not. takes_operands(v)) cycle
      if (first == 0) then
        first = order(1)
        call put_in_front(first)
      end if
      call store_operands(v, b)
      call unlink(v)
      end_kind(b) = e_jump
      end_value(b) = 0
      to_1(b) = first
      to_2(b) = 0
      is_changed = .true.
    end do
  end subroutine begin_again

  function tail_of(b, name) result(v)                ! the call at the end of b whose result, if there is one, is that of the procedure
    integer, intent(in) :: b, name
    integer :: v, w, p, c, k, result, steps
    integer, parameter :: most_steps = 10
    v = 0
    w = first_of(b)
    do while (w > 0)
      if (next_of(w) == 0) then
        if (code_of(w) == o_call .and. a_of(w) == name) v = w
      end if
      w = next_of(w)
    end do
    if (v == 0) return
    result = v
    p = b
    c = b
    do steps = 1, most_steps
      if (end_kind(c) == e_return) then
        w = 0
        if (end_value(c) > 0) w = final_value(end_value(c))
        if (w > 0) then
          if (w /= result) v = 0
        end if
        return
      end if
      if (end_kind(c) /= e_jump) exit
      p = c
      c = to_1(c)
      w = first_of(c)
      do while (w > 0)                               ! only phis, and the result with more bits
        if (code_of(w) == c_phi) then
          do k = x_of(w), x_of(w) + y_of(w) - 1
            if (operand_from(k) /= p) cycle
            if (final_value(operand(k)) == result) result = w
            exit
          end do
        else if (code_of(w) == o_convert) then
          if (final_value(x_of(w)) == result .and. type_bytes(type_of(w)) >= type_bytes(a_of(w))) result = w
        else
          v = 0
          return
        end if
        w = next_of(w)
      end do
    end do
    v = 0
  end function tail_of

  function owns_nothing_known() result(answer)       ! nobody has the address of a local variable or a parameter
    logical :: answer
    integer :: i, v
    call find_shared()
    answer = .false.
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == o_local .and. a_of(v) == 0) return
        if (owner_of(v) > 0) then
          if (is_shared(owner_of(v))) return
        end if
        v = next_of(v)
      end do
    end do
    answer = .true.
  end function owns_nothing_known

  subroutine put_in_front(first)                     ! a block that nobody jumps to
    integer, intent(in) :: first
    integer :: i, b
    b = new_block()
    end_kind(b) = e_jump
    to_1(b) = first
    order_count = order_count + 1
    call grow(order, order_count)
    do i = order_count, 2, -1
      order(i) = order(i - 1)
    end do
    order(1) = b
  end subroutine put_in_front

  function takes_operands(v) result(answer)          ! each parameter is only loaded as a whole, as an operand gives it
    integer, intent(in) :: v
    logical :: answer
    integer :: i, w, x
    answer = .false.
    do i = 1, reached_count
      w = first_of(sequence(i))
      do while (w > 0)
        if (code_of(w) == o_load .or. code_of(w) == o_store) then
          x = final_value(x_of(w))
          if (code_of(x) == o_parameter) then
            if (n_of(x) + n_of(w) /= 0 .or. a_of(x) >= y_of(v)) return
            if (type_of(w) /= type_of_loads((a_of(x)))) return
            x = final_value(operand(x_of(v) + y_of(v) - 1 - a_of(x)))
            if (type_is_real(type_of(x)) .neqv. type_is_real(type_of(w))) return
            if (type_is_real(type_of(x)) .and. type_of(x) /= type_of(w)) return
          end if
        end if
        w = next_of(w)
      end do
    end do
    answer = .true.
  end function takes_operands

  subroutine store_operands(v, b)                    ! at the end of b, with the type of the loads
    integer, intent(in) :: v, b
    integer :: k, x, w, type, address
    do k = 0, y_of(v) - 1
      type = type_of_loads(k)
      if (type == t_none) cycle
      x = final_value(operand(x_of(v) + y_of(v) - 1 - k))
      if (type_of(x) /= type) then
        w = make_value(o_convert, type, x, 0, 0_int64)
        a_of(w) = type_of(x)
        call link_last(b, w)
        x = w
      end if
      address = make_value(o_parameter, t_u64, 0, 0, 0_int64)
      a_of(address) = k
      call link_last(b, address)
      w = make_value(o_store, type, address, x, 0_int64)
      call link_last(b, w)
    end do
  end subroutine store_operands

  function type_of_loads(k) result(type)
    integer, intent(in) :: k
    integer :: type, v
    type = t_none
    do v = 1, values_count
      if (code_of(v) /= o_load .or. block_of(v) == 0) cycle
      if (code_of(final_value(x_of(v))) /= o_parameter) cycle
      if (a_of(final_value(x_of(v))) == k) type = type_of(v)
    end do
  end function type_of_loads

end module tail_calls
