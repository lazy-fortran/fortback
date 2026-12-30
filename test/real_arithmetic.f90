! The arithmetic on bits against that of the processor: random numbers near each other and far apart, short digits, zeros
program test_real_arithmetic
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use real_arithmetic, only: calculate_real
  use ir, only: t_f32, t_f64, o_add, o_subtract, o_multiply, o_divide
  implicit none
  integer, parameter :: codes(4) = [o_add, o_subtract, o_multiply, o_divide]
  integer(int64), parameter :: low_half = 4294967295_int64
  integer(int64) :: a, b, r, expected
  real(real64) :: q(4)
  integer :: i, spread, wrong, unknown
  logical :: is_known
  wrong = 0
  unknown = 0
  do i = 1, 2000000
    call random_number(q)
    spread = 70
    if (mod(i, 7) == 0) spread = 1000
    if (mod(i, 11) == 0) spread = 3
    a = made(q(1), q(3), spread, mod(i, 5) == 0, mod(i, 2) == 0)
    b = made(q(2), q(4), spread, mod(i, 3) == 0, mod(i, 4) < 2)
    if (mod(i, 9973) == 0) a = ishft(int(mod(i/9973, 2), int64), 63)
    if (mod(i, 9967) == 0) b = ishft(int(mod(i/9967, 2), int64), 63)
    call calculate_real(codes(1 + mod(i, 4)), t_f64, a, b, r, is_known)
    expected = transfer(with_64(1 + mod(i, 4), transfer(a, 0.0_real64), transfer(b, 0.0_real64)), expected)
    if (is_known .and. r /= expected) wrong = wrong + 1
    if (.not. is_known) unknown = unknown + 1
    if (spread > 100) cycle
    a = iand(int(transfer(real(transfer(a, 0.0_real64), real32), 1_int32), int64), low_half)
    b = iand(int(transfer(real(transfer(b, 0.0_real64), real32), 1_int32), int64), low_half)
    call calculate_real(codes(1 + mod(i, 4)), t_f32, a, b, r, is_known)
    expected = iand(int(transfer(with_32(1 + mod(i, 4), short(a), short(b)), 1_int32), int64), low_half)
    if (is_known .and. r /= expected) wrong = wrong + 1
    if (.not. is_known) unknown = unknown + 1
  end do
  if (wrong > 0) error stop 'real arithmetic: other bits than the processor'
  if (unknown > 1000) error stop 'real arithmetic: too many results are not known'   ! quotients by zero, too large or small
contains
  integer(int64) function made(digits, power, spread, is_short, is_negative)
    real(real64), intent(in) :: digits, power
    integer, intent(in) :: spread
    logical, intent(in) :: is_short, is_negative
    made = int(digits*2.0_real64**52, int64)
    if (is_short) made = iand(made, not(ishft(1_int64, 40) - 1))
    made = ior(made, ishft(int(1023 + (power - 0.5_real64)*spread, int64), 52))
    if (is_negative) made = ior(made, ishft(1_int64, 63))
  end function made

  real(real32) function short(bits)
    integer(int64), intent(in) :: bits
    integer(int64) :: signed
    signed = bits
    if (signed > 2147483647) signed = signed - 4294967296_int64
    short = transfer(int(signed, int32), short)
  end function short

  real(real64) function with_64(code, x, y)
    integer, intent(in) :: code
    real(real64), intent(in) :: x, y
    with_64 = x + y
    if (code == 2) with_64 = x - y
    if (code == 3) with_64 = x*y
    if (code == 4) with_64 = x/y
  end function with_64

  real(real32) function with_32(code, x, y)
    integer, intent(in) :: code
    real(real32), intent(in) :: x, y
    with_32 = x + y
    if (code == 2) with_32 = x - y
    if (code == 3) with_32 = x*y
    if (code == 4) with_32 = x/y
  end function with_32
end program test_real_arithmetic
