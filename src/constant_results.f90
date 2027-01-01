! An operation whose operands are constants, as the processor would calculate it.
module constant_results
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, type_is_signed, t_u32, t_u64, t_f32, o_add, o_subtract, o_multiply, o_divide, o_remainder, o_and, &
                o_or, o_xor, o_shift_left, o_shift_right, o_negate, o_equal, o_not_equal, o_less, o_less_equal, o_greater, &
                o_leading_zeros, o_convert
  use values, only: code_of, type_of, x_of, y_of, n_of, a_of, is_constant, is_short, is_fused
  use value_facts, only: is_calm, canonical, is_comparison
  use real_arithmetic, only: calculate_real, compare_reals
  implicit none
  private
  public :: find_constant_result

contains

  function zeros_before(n) result(count)             ! in front of the first bit that is 1, of 64
    integer(int64), intent(in) :: n
    integer(int64) :: count
    count = 0
    do while (count < 64 .and. ishft(n, int(count)) >= 0)
      count = count + 1
    end do
  end function zeros_before

  function truth_of(code, a, b) result(n)            ! of a comparison
    integer, intent(in) :: code
    integer(int64), intent(in) :: a, b
    integer(int64) :: n
    logical :: holds
    select case (code)
    case (o_equal)
      holds = a == b
    case (o_not_equal)
      holds = a /= b
    case (o_less)
      holds = a < b
    case (o_less_equal)
      holds = a <= b
    case (o_greater)
      holds = a > b
    case default
      holds = a >= b
    end select
    n = 0
    if (holds) n = 1
  end function truth_of

  subroutine find_constant_result(v, n, is_known)    ! the bits n of the value v
    integer, intent(in) :: v
    integer(int64), intent(out) :: n
    logical, intent(out) :: is_known
    integer :: code, type, from, order
    integer(int64) :: a, b
    n = 0
    is_known = .false.
    if (.not. is_constant(x_of(v))) return
    code = code_of(v)
    type = type_of(v)
    from = a_of(v)
    a = n_of(x_of(v))
    if (y_of(v) == 0) then
      select case (code)
      case (o_negate)
        is_known = type_is_real(type) .or. is_calm(a)
        if (.not. type_is_real(type) .and. is_known) n = -a
        if (type_is_real(type)) n = ieor(a, ishft(1_int64, 63))
        if (type == t_f32) n = ieor(a, 2147483648_int64)
      case (o_leading_zeros)
        is_known = .true.
        n = zeros_before(a)
      case (o_convert)
        if (type_is_real(from)) return
        if (type_is_real(type)) then
          if (type_is_signed(from)) call real_bits(type, a, n, is_known)
        else
          is_known = .true.
          n = a
          if (from == t_u32) n = iand(a, 4294967295_int64)
        end if
      end select
      return
    end if
    if (.not. is_constant(y_of(v))) return
    b = n_of(y_of(v))
    if (is_comparison(code)) then
      if (type_is_real(from)) then
        call compare_reals(from, a, b, order, is_known)
        a = order
        b = 0
      else
        is_known = from /= t_u64 .or. a >= 0 .and. b >= 0
        if (from == t_u32) a = iand(a, 4294967295_int64)
        if (from == t_u32) b = iand(b, 4294967295_int64)
      end if
      if (is_known) n = truth_of(code, a, b)
    else if (type_is_real(type)) then                ! with is_fused the product would get a rounding of its own
      if (n_of(v) /= is_fused) call calculate_real(code, type, a, b, n, is_known)
    else
      call calculate(code, type, a, b, n, is_known)
    end if
  end subroutine find_constant_result

  subroutine calculate(code, type, a, b, r, is_known)
    integer, intent(in) :: code, type
    integer(int64), intent(in) :: a, b
    integer(int64), intent(out) :: r
    logical, intent(out) :: is_known
    logical :: are_calm
    are_calm = is_calm(a) .and. is_calm(b)
    is_known = .true.
    r = 0
    select case (code)
    case (o_and)
      r = iand(a, b)
    case (o_or)
      r = ior(a, b)
    case (o_xor)
      r = ieor(a, b)
    case (o_add)
      if (are_calm) r = a + b
      is_known = are_calm
    case (o_subtract)
      if (are_calm) r = a - b
      is_known = are_calm
    case (o_multiply)
      is_known = is_short(a) .and. is_short(b)
      if (is_known) r = a*b
    case (o_divide, o_remainder)
      is_known = are_calm .and. b /= 0 .and. type_is_signed(type)
      if (.not. is_known) return
      if (code == o_divide) r = a/b
      if (code == o_remainder) r = mod(a, b)
    case (o_shift_left)
      is_known = b >= 0 .and. b < 32 .and. is_short(a)
      if (is_known) r = a*ishft(1_int64, int(b))
    case (o_shift_right)
      is_known = b >= 0 .and. b < 63 .and. a >= 0
      if (is_known) r = ishft(a, -int(b))
    case default
      is_known = .false.
    end select
    if (is_known) r = canonical(type, r)
  end subroutine calculate

  subroutine real_bits(type, n, bits, is_known)      ! of a whole number that the type holds exactly
    integer, intent(in) :: type
    integer(int64), intent(in) :: n
    integer(int64), intent(out) :: bits
    logical, intent(out) :: is_known
    integer :: digits, power, bias
    integer(int64) :: m
    digits = 52
    bias = 1023
    if (type == t_f32) digits = 23
    if (type == t_f32) bias = 127
    bits = 0
    is_known = .true.
    if (n == 0) return
    is_known = n > -ishft(1_int64, digits) .and. n < ishft(1_int64, digits)
    if (.not. is_known) return
    m = abs(n)
    power = digits
    do while (m < ishft(1_int64, digits))
      m = 2*m
      power = power - 1
    end do
    bits = m - ishft(1_int64, digits) + ishft(int(power + bias, int64), digits)
    if (n < 0 .and. type == t_f32) bits = bits + 2147483648_int64
    if (n < 0 .and. type /= t_f32) bits = ior(bits, ishft(1_int64, 63))
  end subroutine real_bits

end module constant_results
