! Sum, difference, product and quotient of the bits of two real numbers, calculated with integers only, so every machine gives the
! same bytes. Rounded once to the nearest number, an even last digit if two are as near. Zeros and normal numbers only
module real_arithmetic
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: t_f32, t_f64, o_add, o_subtract, o_multiply, o_divide, o_smaller, o_larger
  implicit none
  private
  public :: calculate_real, compare_reals, real_as_double, inverse_power_of_2

  integer(int64), parameter :: two52 = 4503599627370496_int64
  integer(int64), parameter :: two54 = 18014398509481984_int64
  integer(int64), parameter :: no_sign = 9223372036854775807_int64                  ! all bits but the sign

contains

  function is_normal(x, digits, last) result(answer) ! or zero
    integer(int64), intent(in) :: x
    integer, intent(in) :: digits, last
    logical :: answer
    integer(int64) :: exponent
    exponent = iand(ishft(x, -digits), int(last, int64))
    answer = exponent > 0 .and. exponent < last
    if (exponent == 0) answer = iand(x, ishft(1_int64, digits) - 1) == 0
  end function is_normal

  function real_as_double(x) result(r)               ! the bits with 64 for normal ones with 32
    integer(int64), intent(in) :: x
    integer(int64) :: r
    integer(int64) :: bits
    bits = iand(x, 2147483647_int64)
    r = 0
    if (bits /= 0) r = ishft(bits, 29) + ishft(896_int64, 52)
    if (iand(ishft(x, -31), 1_int64) == 1) r = ior(r, ishft(1_int64, 63))
  end function real_as_double

  subroutine shorten(r, is_known)
    integer(int64), intent(inout) :: r
    logical, intent(out) :: is_known
    integer(int64) :: bits, rest, single
    bits = iand(r, no_sign)
    single = 0
    is_known = .true.
    if (bits /= 0) then
      bits = bits - ishft(896_int64, 52)
      is_known = bits >= ishft(1_int64, 52)
      if (.not. is_known) return
      single = ishft(bits, -29)
      rest = iand(bits, 536870911_int64)
      if (rest > 268435456 .or. (rest == 268435456 .and. iand(single, 1_int64) == 1)) single = single + 1
      is_known = single < 2139095040
    end if
    if (r < 0) single = single + 2147483648_int64
    r = single
  end subroutine shorten

  function exponent_of(x) result(exponent)           ! of the last of the 53 digits
    integer(int64), intent(in) :: x
    integer :: exponent
    exponent = int(iand(ishft(x, -52), 2047_int64)) - 1075
  end function exponent_of

  function digits_of(x) result(digits)
    integer(int64), intent(in) :: x
    integer(int64) :: digits
    digits = iand(x, two52 - 1) + two52
  end function digits_of

  function is_zero(x) result(answer)
    integer(int64), intent(in) :: x
    logical :: answer
    answer = iand(x, no_sign) == 0
  end function is_zero

  ! digits*2**exponent, and a little more if has_rest is true. Then digits has at least 55 bits, always at most 62
  subroutine put_together(is_negative, digits, exponent, has_rest, r, is_known)
    logical, intent(in) :: is_negative, has_rest
    integer(int64), intent(in) :: digits
    integer, intent(in) :: exponent
    integer(int64), intent(out) :: r
    logical, intent(out) :: is_known
    integer(int64) :: n, last
    integer :: power
    logical :: is_more
    n = digits
    power = exponent
    is_more = has_rest
    do while (n < two54)
      n = 2*n
      power = power - 1
    end do
    do while (n >= 2*two54)
      if (iand(n, 1_int64) == 1) is_more = .true.
      n = ishft(n, -1)
      power = power + 1
    end do
    last = iand(n, 3_int64)
    n = ishft(n, -2)
    if (last == 3 .or. (last == 2 .and. (is_more .or. iand(n, 1_int64) == 1))) n = n + 1
    power = power + 1077                             ! n is from two52 to 2*two52. The latter raises the exponent by one below
    is_known = power >= 1 .and. power < 2046
    r = 0
    if (is_known) r = n - two52 + ishft(int(power, int64), 52)
    if (is_known .and. is_negative) r = ior(r, ishft(1_int64, 63))
  end subroutine put_together

  subroutine add(x, y, r, is_known)
    integer(int64), intent(in) :: x, y
    integer(int64), intent(out) :: r
    logical, intent(out) :: is_known
    integer(int64) :: large, small, m, n
    integer :: distance
    logical :: has_rest
    is_known = .true.
    r = x
    if (is_zero(x) .and. is_zero(y)) then
      r = iand(x, y)                                 ! -0 only from two of them
      return
    end if
    if (is_zero(y)) return
    r = y
    if (is_zero(x)) return
    large = x
    small = y
    if (iand(x, no_sign) < iand(y, no_sign)) then
      large = y
      small = x
    end if
    distance = exponent_of(large) - exponent_of(small)
    m = ishft(digits_of(large), 8)
    n = ishft(digits_of(small), 8)
    has_rest = distance > 61
    if (distance > 61) n = 0
    if (distance > 0 .and. distance <= 61) then
      has_rest = iand(n, ishft(1_int64, distance) - 1) /= 0
      n = ishft(n, -distance)
    end if
    if ((x < 0) .eqv. (y < 0)) then
      m = m + n
    else
      m = m - n
      if (has_rest) m = m - 1
    end if
    r = 0
    if (m == 0) return
    call put_together(large < 0, m, exponent_of(large) - 8, has_rest, r, is_known)
  end subroutine add

  subroutine multiply(x, y, r, is_known)
    integer(int64), intent(in) :: x, y
    integer(int64), intent(out) :: r
    logical, intent(out) :: is_known
    integer(int64), parameter :: two27 = 134217728
    integer(int64) :: a, b, a1, a2, b1, b2, middle, low, high
    logical :: is_negative
    is_negative = (x < 0) .neqv. (y < 0)
    is_known = .true.
    r = 0
    if (is_zero(x) .or. is_zero(y)) then
      if (is_negative) r = ishft(1_int64, 63)
      return
    end if
    a = digits_of(x)
    b = digits_of(y)
    a1 = a/two27
    a2 = iand(a, two27 - 1)
    b1 = b/two27
    b2 = iand(b, two27 - 1)
    middle = a1*b2 + a2*b1
    low = a2*b2 + iand(middle, two27 - 1)*two27
    high = a1*b1 + middle/two27 + low/two54          ! the product is high*2**54 + low
    low = iand(low, two54 - 1)
    call put_together(is_negative, 32*high + ishft(low, -49), exponent_of(x) + exponent_of(y) + 49, &
                      iand(low, ishft(1_int64, 49) - 1) /= 0, r, is_known)
  end subroutine multiply

  subroutine divide(x, y, r, is_known)
    integer(int64), intent(in) :: x, y
    integer(int64), intent(out) :: r
    logical, intent(out) :: is_known
    integer(int64) :: a, b, n
    integer :: i
    logical :: is_negative
    is_negative = (x < 0) .neqv. (y < 0)
    r = 0
    is_known = .not. is_zero(y)
    if (.not. is_known) return
    if (is_zero(x)) then
      if (is_negative) r = ishft(1_int64, 63)
      return
    end if
    a = digits_of(x)
    b = digits_of(y)
    n = 0
    do i = 1, 57
      n = 2*n
      if (a >= b) then
        a = a - b
        n = n + 1
      end if
      a = 2*a
    end do
    call put_together(is_negative, n, exponent_of(x) - exponent_of(y) - 56, a /= 0, r, is_known)
  end subroutine divide

  ! The number whose product gives the same as the quotient by x, if x is a power of 2
  subroutine inverse_power_of_2(type, x, r, is_known)
    integer, intent(in) :: type
    integer(int64), intent(in) :: x
    integer(int64), intent(out) :: r
    logical, intent(out) :: is_known
    integer(int64) :: exponent
    integer :: digits, last
    r = 0
    is_known = type == t_f64 .or. type == t_f32
    if (.not. is_known) return
    digits = 52
    last = 2046
    if (type == t_f32) digits = 23
    if (type == t_f32) last = 254
    exponent = iand(ishft(x, -digits), int(last + 1, int64))
    is_known = iand(x, ishft(1_int64, digits) - 1) == 0 .and. exponent > 0 .and. exponent < last
    if (.not. is_known) return
    r = x - ishft(exponent, digits) + ishft(last - exponent, digits)
  end subroutine inverse_power_of_2

  ! r = x code y. is_known is false for what is infinite, no number or below the normal numbers, here or in the result
  subroutine calculate_real(code, type, x, y, r, is_known)
    integer, intent(in) :: code, type
    integer(int64), intent(in) :: x, y
    integer(int64), intent(out) :: r
    logical, intent(out) :: is_known
    integer(int64) :: a, b
    integer :: way
    r = 0
    a = x
    b = y
    is_known = type == t_f64 .or. type == t_f32
    if (.not. is_known) return
    if (type == t_f32) then                          ! two roundings, to 53 and to 24 digits, give the same as one
      is_known = is_normal(x, 23, 255) .and. is_normal(y, 23, 255)
      if (.not. is_known) return
      a = real_as_double(x)
      b = real_as_double(y)
    end if
    is_known = is_normal(a, 52, 2047) .and. is_normal(b, 52, 2047)
    if (.not. is_known) return
    select case (code)
    case (o_add)
      call add(a, b, r, is_known)
    case (o_subtract)
      call add(a, ieor(b, ishft(1_int64, 63)), r, is_known)
    case (o_multiply)
      call multiply(a, b, r, is_known)
    case (o_divide)
      call divide(a, b, r, is_known)
    case (o_smaller, o_larger)
      call compare_reals(type, x, y, way, is_known)
      r = y
      if (code == o_smaller .and. way < 0 .or. code == o_larger .and. way > 0) r = x
      return
    case default
      is_known = .false.
    end select
    if (is_known .and. type == t_f32) call shorten(r, is_known)
  end subroutine calculate_real

  ! way is -1 for x < y, 0 for x == y and 1 for x > y. is_known as above
  subroutine compare_reals(type, x, y, way, is_known)
    integer, intent(in) :: type
    integer(int64), intent(in) :: x, y
    integer, intent(out) :: way
    logical, intent(out) :: is_known
    integer(int64) :: a, b
    way = 0
    a = x
    b = y
    is_known = type == t_f64
    if (type == t_f32) then
      is_known = is_normal(x, 23, 255) .and. is_normal(y, 23, 255)
      if (is_known) a = real_as_double(x)
      if (is_known) b = real_as_double(y)
    end if
    if (is_known) is_known = is_normal(a, 52, 2047) .and. is_normal(b, 52, 2047)
    if (.not. is_known) return
    if (a < 0) a = -iand(a, no_sign)                 ! both zeros become the same
    if (b < 0) b = -iand(b, no_sign)
    if (a < b) way = -1
    if (a > b) way = 1
  end subroutine compare_reals

end module real_arithmetic
