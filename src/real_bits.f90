! Bits of real numbers that an operation changes, as for abs or sign: the operations take place in the registers for real numbers, as
! values with lanes of which only the low one counts. The way to a register for whole numbers and back takes several cycles.
module real_bits
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, type_is_signed, t_none, t_i64, t_f32, t_f64, t_i32, o_constant, o_add, o_subtract, &
                o_multiply, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_negate, o_convert
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, a_of, n_of, index_of, block_of, block_count, end_value, &
                    operand, make_value, link_before, has_list, is_constant, lanes_of, wide_used, grow, c_bits, c_pair
  use processor, only: is_arm64, has_avx2
  implicit none
  private
  public :: keep_bits_in_place

  integer, allocatable :: fits(:)                    ! 1: v can stand in a register for real numbers
  logical :: is_changed
  !$omp threadprivate(fits, is_changed)

contains

  subroutine keep_bits_in_place()
    integer :: v, known, count
    if (.not. (is_arm64 .or. has_avx2)) return
    known = values_count
    call grow(fits, known + 1)
    count = 0
    do v = 1, known
      fits(v) = 0
      if (block_of(v) == 0 .or. lanes_of(v) > 0) cycle
      if (is_known(v)) fits(v) = 1
      if (is_bits_of_real(v)) count = count + 1
    end do
    if (count == 0) return
    is_changed = .true.
    do while (is_changed)
      is_changed = .false.
      do v = 1, known
        if (block_of(v) > 0) call judge(v)
      end do
      do v = 1, block_count
        call refuse((end_value(v)))
      end do
    end do
    do v = 1, known
      if (fits(v) == 1) call move(v)
      if (fits(v) == 2) call move_convert(v)
    end do
  end subroutine keep_bits_in_place

  function is_bits_of_real(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (code_of(v) /= c_bits .or. lanes_of(v) > 0 .or. type_is_real(type_of(v))) return
    if (.not. type_is_real(a_of(v))) return
    answer = type_bytes(type_of(v)) == type_bytes(a_of(v)) .and. type_bytes(a_of(v)) >= 4
  end function is_bits_of_real

  function is_known(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: code, bytes
    answer = .false.
    if (type_of(v) == t_none .or. type_is_real(type_of(v))) return
    bytes = type_bytes(type_of(v))
    if (bytes < 4) return
    code = code_of(v)
    if (code == c_bits) answer = is_bits_of_real(v)
    if (code == o_and .or. code == o_or .or. code == o_xor .or. code == o_add .or. code == o_subtract .or. code == o_negate) &
      answer = .true.
    if (code == o_shift_left .or. code == o_shift_right) then
      if (is_constant(y_of(v))) answer = n_of(y_of(v)) > 0 .and. n_of(y_of(v)) < 8*bytes
      if (code == o_shift_right .and. bytes == 8 .and. type_is_signed(type_of(v))) answer = .false.
    end if
    if (code == o_multiply .and. is_constant(y_of(v))) answer = doublings(n_of(y_of(v))) > 0
    if (code == o_convert .and. .not. type_is_real(a_of(v))) answer = bytes == type_bytes(a_of(v))
  end function is_known

  function doublings(n) result(k)                    ! n = 2**k, or k = 0
    integer(int64), intent(in) :: n
    integer :: k
    do k = 62, 1, -1
      if (ishft(1_int64, k) == n) return
    end do
    k = 0
  end function doublings

  subroutine refuse(v)
    integer, intent(in) :: v
    if (v == 0) return
    if (fits(v) /= 1) return
    fits(v) = 0
    is_changed = .true.
  end subroutine refuse

  subroutine judge(v)                                ! what v needs, and what it does with its operands
    integer, intent(in) :: v
    integer :: k, x, y
    if (has_list(code_of(v))) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        call refuse((operand(k)))
      end do
      call refuse((z_of(v)))
      return
    end if
    x = x_of(v)
    y = y_of(v)
    if (fits(v) == 1 .and. code_of(v) /= c_bits) then
      if (.not. is_there(x)) call refuse_without(v, y)
      if (y > 0 .and. fits(v) == 1) then
        if (.not. is_there(y)) call refuse_without(v, x)
      end if
    end if
    if (code_of(v) == o_convert .and. type_of(v) == t_f32 .and. a_of(v) == t_i32 .and. lanes_of(v) == 0) then
      fits(v) = 2*fits(x)                            ! 2: a number that becomes a real there
    else if (fits(v) == 0) then
      if (code_of(v) /= c_bits .or. .not. type_is_real(type_of(v)) .or. lanes_of(v) > 0) call refuse(x)
      call refuse(y)
      call refuse((z_of(v)))
      call refuse((index_of(v)))
    end if
  end subroutine judge

  subroutine refuse_without(v, other)                ! logic can get one of its operands from a register for whole numbers
    integer, intent(in) :: v, other
    if (code_of(v) == o_and .or. code_of(v) == o_or .or. code_of(v) == o_xor) then
      if (fits(other) == 1) return
    end if
    call refuse(v)
  end subroutine refuse_without

  function is_there(x) result(answer)
    integer, intent(in) :: x
    logical :: answer
    answer = is_constant(x) .or. fits(x) == 1 .or. is_bits_of_real(x)
  end function is_there

  subroutine move(v)
    integer, intent(in) :: v
    integer :: k
    integer(int64) :: n
    lanes_of(v) = 16/type_bytes(type_of(v))
    wide_used = .true.
    if (code_of(v) == o_negate) then
      code_of(v) = o_subtract
      y_of(v) = x_of(v)
      k = in_real_register(0_int64, v)
      x_of(v) = k
    else if (code_of(v) /= c_bits) then
      k = operand_for(v, (x_of(v)))
      x_of(v) = k
      if (code_of(v) == o_multiply) then
        code_of(v) = o_shift_left
        n_of(v) = doublings(n_of(y_of(v)))
        y_of(v) = 0
      else if (code_of(v) == o_shift_left .or. code_of(v) == o_shift_right) then
        n = n_of(y_of(v))
        n_of(v) = n
        y_of(v) = 0
      else if (code_of(v) == o_convert) then
        code_of(v) = c_bits
      else
        k = operand_for(v, (y_of(v)))
        y_of(v) = k
      end if
    end if
  end subroutine move

  subroutine move_convert(v)
    integer, intent(in) :: v
    integer :: w, x
    x = operand_for(v, (x_of(v)))
    w = make_value(o_convert, t_f32, x, 0, 0_int64)
    a_of(w) = t_i32
    lanes_of(w) = 4
    call link_before(w, v)
    code_of(v) = c_bits
    x_of(v) = w
    a_of(v) = t_f32
  end subroutine move_convert

  function operand_for(v, x) result(w)               ! x as an operand of v
    integer, intent(in) :: v, x
    integer :: w
    if (is_constant(x)) then
      w = in_real_register(n_of(x), v)
    else if (is_bits_of_real(x)) then                ! the real number itself has them
      w = x_of(x)
    else if (fits(x) == 0) then
      w = make_value(c_bits, t_i64, x, 0, 0_int64)
      a_of(w) = t_i64
      lanes_of(w) = 2
      call link_before(w, v)
    else
      w = x
      if (code_of(x) == c_bits) then                 ! the real number itself has the bits
        if (type_is_real(type_of(x_of(x)))) w = x_of(x)
      end if
    end if
  end function operand_for

  function in_real_register(n, v) result(w)          ! the bits n in front of v
    integer(int64), intent(in) :: n
    integer, intent(in) :: v
    integer :: w, x
    x = make_value(o_constant, t_f64, 0, 0, n)
    call link_before(x, v)
    if (is_arm64) w = make_value(c_bits, t_i64, x, 0, 0_int64)
    if (.not. is_arm64) w = make_value(c_pair, t_i64, x, x, 0_int64)
    a_of(w) = t_f64
    lanes_of(w) = 2
    call link_before(w, v)
  end function in_real_register

end module real_bits
