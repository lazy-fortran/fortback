! Which numbers a whole number of the program can be, and how many bits show it.
module number_ranges
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, type_is_signed, t_u32, t_u64, o_constant, o_add, o_subtract, o_multiply, o_divide, &
                o_and, o_or, o_xor, o_shift_left, o_shift_right, o_equal, o_greater_equal, o_less, o_greater, o_convert
  use values, only: code_of, type_of, x_of, y_of, z_of, a_of, n_of, c_select
  implicit none
  private
  public :: find_range, find_range_as, find_bits, is_never_negative, has_32_bits
  public :: range_of_type, endless

  integer(int64), parameter :: endless = 9223372036854775807_int64

contains

  recursive subroutine find_range(v, depth, low, high)
    integer, intent(in) :: v, depth
    integer(int64), intent(out) :: low, high
    integer(int64) :: a, b, c, d, n
    call range_of_type((type_of(v)), low, high)
    if (depth == 0) return
    if (code_of(v) == o_constant) then
      low = n_of(v)
      if (type_of(v) == t_u32) low = iand(low, 4294967295_int64)
      if (type_of(v) == t_u64 .and. low < 0) low = 0
      if (type_of(v) == t_u64 .and. n_of(v) < 0) return
      high = low
      return
    end if
    if (code_of(v) >= o_equal .and. code_of(v) <= o_greater_equal) then
      low = 0
      high = 1
      return
    end if
    if (code_of(v) == c_select) then
      call find_range_as((x_of(v)), (type_of(v)), depth - 1, a, b)
      call find_range_as((y_of(v)), (type_of(v)), depth - 1, c, d)
      low = min(a, c)
      high = max(b, d)
      if (x_of(z_of(v)) /= x_of(v) .or. y_of(z_of(v)) /= y_of(v) .or. a_of(z_of(v)) /= type_of(v)) return
      if (code_of(z_of(v)) == o_less) high = min(b, d)                  ! the smaller one of the two
      if (code_of(z_of(v)) == o_greater) low = max(a, c)
      return
    end if
    if (code_of(v) == o_convert) then
      if (type_is_real(a_of(v))) return
      call find_range_as((x_of(v)), (a_of(v)), depth - 1, a, b)
      call take_range((type_of(v)), a, b, low, high)
      return
    end if
    if (code_of(v) < o_add .or. code_of(v) > o_shift_right) return
    call find_range_as((x_of(v)), (type_of(v)), depth - 1, a, b)
    call find_range_as((y_of(v)), (type_of(v)), depth - 1, c, d)
    select case (code_of(v))
    case (o_and)
      if (a < 0 .and. c < 0) return
      low = 0
      high = min(b, d)
      if (a < 0) high = d
      if (c < 0) high = b
    case (o_or, o_xor)
      if (a < 0 .or. c < 0 .or. b > 4611686018427387903_int64 .or. d > 4611686018427387903_int64) return
      n = 1
      do while (n <= max(b, d))
        n = 2*n
      end do
      low = 0
      high = n - 1
    case (o_add)
      if (.not. are_small(a, b, c, d, 40)) return
      call take_range((type_of(v)), a + c, b + d, low, high)
    case (o_subtract)
      if (.not. are_small(a, b, c, d, 40)) return
      call take_range((type_of(v)), a - d, b - c, low, high)
    case (o_multiply)
      if (a == -endless .or. c == -endless) return
      n = max(abs(c), abs(d), 1_int64)
      if (max(abs(a), abs(b)) > endless/n) return
      call take_range((type_of(v)), min(a*c, a*d, b*c, b*d), max(a*c, a*d, b*c, b*d), low, high)
    case (o_divide)
      if (a < 0 .or. c < 1 .or. b == endless) return
      low = a/d
      high = b/c
    case (o_shift_left)
      if (c /= d .or. c < 0 .or. c > 20 .or. a < 0) return
      if (.not. are_small(a, b, c, d, 40)) return
      call take_range((type_of(v)), a*ishft(1_int64, int(c)), b*ishft(1_int64, int(c)), low, high)
    case (o_shift_right)
      if (c /= d .or. c < 1 .or. c > 62) return
      if (a >= 0) then
        low = ishft(a, -int(c))
        high = ishft(b, -int(c))
        if (b == endless) high = ishft(-1_int64, -int(c))        ! it can be larger without a sign
      else if (a > -endless) then
        n = ishft(1_int64, int(c))
        low = -((n - 1 - a)/n)
        high = ishft(max(b, 0_int64), -int(c))
      end if
    end select
  end subroutine find_range

  recursive subroutine find_range_as(v, type, depth, low, high)          ! an operation can read the bits as another type
    integer, intent(in) :: v, type, depth
    integer(int64), intent(out) :: low, high
    integer(int64) :: a, b
    call find_range(v, depth, a, b)
    call take_range(type, a, b, low, high)
  end subroutine find_range_as

  function are_small(a, b, c, d, bits) result(answer)
    integer(int64), intent(in) :: a, b, c, d
    integer, intent(in) :: bits
    logical :: answer
    integer(int64) :: limit
    limit = ishft(1_int64, bits)
    answer = a >= -limit .and. b <= limit .and. c >= -limit .and. d <= limit
  end function are_small

  subroutine range_of_type(type, low, high)
    integer, intent(in) :: type
    integer(int64), intent(out) :: low, high
    low = -endless
    high = endless
    if (type_is_real(type)) return
    if (.not. type_is_signed(type)) low = 0
    if (type_bytes(type) == 8) return
    high = ishft(1_int64, 8*type_bytes(type)) - 1
    if (.not. type_is_signed(type)) return
    high = high/2
    low = -high - 1
  end subroutine range_of_type

  subroutine take_range(type, a, b, low, high)       ! a to b if the type has these numbers
    integer, intent(in) :: type
    integer(int64), intent(in) :: a, b
    integer(int64), intent(out) :: low, high
    call range_of_type(type, low, high)
    if (a < low .or. b > high .or. b == endless) return
    low = a
    high = b
  end subroutine take_range

  subroutine find_bits(v, type, is_compared, bits)   ! that show the whole number. is_compared: with a sign
    integer, intent(in) :: v, type
    logical, intent(in) :: is_compared
    integer, intent(out) :: bits
    integer(int64) :: low, high
    call find_range_as(v, type, 8, low, high)
    bits = 8
    if (low >= 0 .and. .not. is_compared) then
      do while (bits < 64)
        if (high < ishft(1_int64, bits)) return
        bits = 2*bits
      end do
    else
      do while (bits < 64)
        if (high < ishft(1_int64, bits - 1) .and. low >= -ishft(1_int64, bits - 1)) return
        bits = 2*bits
      end do
    end if
  end subroutine find_bits

  function is_never_negative(v, type) result(answer)
    integer, intent(in) :: v, type
    logical :: answer
    integer(int64) :: low, high
    call find_range_as(v, type, 8, low, high)
    answer = low >= 0
  end function is_never_negative

  function has_32_bits(v) result(answer)             ! and no sign
    integer, intent(in) :: v
    logical :: answer
    integer(int64) :: low, high
    call find_range(v, 8, low, high)
    answer = low >= 0 .and. high <= 4294967295_int64
  end function has_32_bits

end module number_ranges
