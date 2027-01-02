! What the rules of simpler_values.f90 and other passes ask about values and numbers, and how rules make new values.
module value_facts
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, type_is_signed, t_i8, t_i16, t_i32, t_i64, t_u8, t_u16, t_u32, t_u64, t_f32, &
                o_constant, o_divide, o_address, o_local, o_parameter, o_load, o_add, o_multiply, o_and, o_or, o_xor, &
                o_shift_right, o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal, o_convert, &
                o_smaller, o_larger
  use values, only: code_of, type_of, x_of, y_of, z_of, n_of, a_of, make_value, link_before, is_constant, is_short, &
                    lanes_of, final_value, c_select
  use number_ranges, only: find_range, find_range_as, range_of_type, endless
  use processor, only: inverts_divisors
  use real_arithmetic, only: calculate_real, inverse_power_of_2
  implicit none
  private
  public :: new_value, new_number, moved_place, new_choice, make_choice
  public :: type_is_whole, type_is_long, same_register, unsigned, bits_of, one_of
  public :: is_calm, canonical, has_one_bit, power_for, divides_quickly, factor_for, has_inverse, inverse_of
  public :: is_comparison, opposite, mirrored, holds_for_equal, is_truth, is_truth_within, never_negative, &
            covers, is_place, has_result, result_of, is_truth_of_choice

  integer(int64), parameter :: calm = 1099511627776_int64        ! products and sums of smaller numbers stay in 64 bits
  integer(int64), parameter :: farthest = 1073741824_int64       ! distance in an address

contains

  ! ------ New values in front of place

  function new_value(code, type, x, y, z, a, place) result(v)
    integer, intent(in) :: code, type, x, y, z, a, place
    integer :: v
    v = make_value(code, type, x, y, 0_int64)
    z_of(v) = z
    a_of(v) = a
    call link_before(v, place)
  end function new_value

  function new_number(type, n, place) result(v)
    integer, intent(in) :: type, place
    integer(int64), intent(in) :: n
    integer :: v
    v = make_value(o_constant, type, 0, 0, n)
    call link_before(v, place)
  end function new_number

  function moved_place(x, distance, place) result(v) ! the address x of a variable or parameter, or one so many bytes behind it
    integer, intent(in) :: x, place
    integer(int64), intent(in) :: distance
    integer :: v
    v = new_value((code_of(x)), (type_of(x)), 0, 0, 0, (a_of(x)), place)
    n_of(v) = n_of(x) + distance
  end function moved_place

  function new_choice(type, one, other, c) result(v)
    integer, intent(in) :: type, one, other, c
    integer :: v
    v = make_value(c_select, type, one, other, 0_int64)
    call make_choice(v, one, other, c)
  end function new_choice

  ! v becomes one if c is true, otherwise other. Of two real numbers that c compares it is the smaller or the larger one. Equal ones
  ! and those with a NaN give the second operand then
  subroutine make_choice(v, one, other, c)
    integer, intent(in) :: v, one, other, c
    integer :: x, y
    code_of(v) = c_select
    x_of(v) = one
    y_of(v) = other
    z_of(v) = c
    if (.not. type_is_real(type_of(v)) .or. a_of(c) /= type_of(v)) return
    if (code_of(c) /= o_less .and. code_of(c) /= o_greater) return
    x = final_value(x_of(c))
    y = final_value(y_of(c))
    if (final_value(one) == x .and. final_value(other) == y) then
      code_of(v) = o_smaller
      if (code_of(c) == o_greater) code_of(v) = o_larger
    else if (final_value(one) == y .and. final_value(other) == x) then
      code_of(v) = o_larger
      if (code_of(c) == o_greater) code_of(v) = o_smaller
    end if
    if (code_of(v) /= c_select) z_of(v) = 0
  end subroutine make_choice

  function is_place(x, distance) result(answer)
    integer, intent(in) :: x
    integer(int64), intent(in) :: distance
    logical :: answer
    answer = code_of(x) == o_local .or. code_of(x) == o_address .or. code_of(x) == o_parameter
    if (answer) answer = is_calm(distance) .and. abs(n_of(x) + distance) <= farthest
  end function is_place

  ! ------ Types

  function type_is_whole(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    answer = .not. type_is_real(type)
  end function type_is_whole

  function type_is_long(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    answer = type_bytes(type) == 8 .and. .not. type_is_real(type)
  end function type_is_long

  function same_register(from, to) result(answer)    ! a register holds numbers of both types in the same way
    integer, intent(in) :: from, to
    logical :: answer
    answer = from == to
    if (answer .or. type_is_real(from) .or. type_is_real(to)) return
    if (type_bytes(to) == 4) answer = type_bytes(from) <= 4
    if (type_bytes(to) == 8) answer = type_bytes(from) == 8
  end function same_register

  function unsigned(type) result(other)
    integer, intent(in) :: type
    integer :: other
    other = t_u32
    if (type_bytes(type) == 8) other = t_u64
  end function unsigned

  function bits_of(type) result(count)
    integer, intent(in) :: type
    integer(int64) :: count
    count = 8*type_bytes(type)
  end function bits_of

  function one_of(type) result(bits)
    integer, intent(in) :: type
    integer(int64) :: bits
    bits = 1
    if (type == t_f32) then
      bits = 1065353216
    else if (type_is_real(type)) then
      bits = ishft(1023_int64, 52)
    end if
  end function one_of

  ! ------ Numbers

  function is_calm(n) result(answer)
    integer(int64), intent(in) :: n
    logical :: answer
    answer = n > -calm .and. n < calm
  end function is_calm

  ! The bits that a register holds for the number n of this type
  function canonical(type, n) result(c)
    integer, intent(in) :: type
    integer(int64), intent(in) :: n
    integer(int64) :: c
    c = n
    select case (type)
    case (t_i8)
      c = iand(n, 255_int64)
      if (c > 127) c = c - 256
    case (t_u8)
      c = iand(n, 255_int64)
    case (t_i16)
      c = iand(n, 65535_int64)
      if (c > 32767) c = c - 65536
    case (t_u16)
      c = iand(n, 65535_int64)
    case (t_i32, t_u32)                              ! also those without sign: only 32 bits count
      c = iand(n, 4294967295_int64)
      if (c > 2147483647_int64) c = c - 4294967296_int64
    end select
  end function canonical

  function power_for(n) result(p)                    ! the smallest one with n <= 2**p
    integer(int64), intent(in) :: n
    integer(int64) :: p
    p = 0
    do while (p < 62 .and. ishft(1_int64, int(p)) < n)
      p = p + 1
    end do
  end function power_for

  function has_one_bit(n, type) result(answer)       ! n = 2**p for 0 < p, and this type holds 2*n
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    logical :: answer
    answer = .false.
    if (n < 2 .or. .not. is_calm(n)) return
    answer = iand(n, n - 1) == 0 .and. power_for(n) < bits_of(type) - 1
  end function has_one_bit

  function divides_quickly(n, type) result(answer)   ! x/n needs no division
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    logical :: answer
    answer = n > 1 .and. type == t_i32 .and. is_short(n)
    if (.not. answer .and. type_bytes(type) >= 4) answer = has_one_bit(n, type)
  end function divides_quickly

  function factor_for(n) result(factor)              ! instead of a division by n, see rules_of_values.f90
    integer(int64), intent(in) :: n
    integer(int64) :: factor
    factor = ishft(1_int64, 31 + int(power_for(n)))/n + 1
  end function factor_for

  function has_inverse(n, type) result(answer)       ! x/n = x*(1/n), n given by its bits
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    logical :: answer
    integer(int64) :: bits
    call find_inverse(n, type, bits, answer)
  end function has_inverse

  function inverse_of(n, type) result(bits)
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    integer(int64) :: bits
    logical :: is_known
    call find_inverse(n, type, bits, is_known)
  end function inverse_of

  subroutine find_inverse(n, type, bits, is_known)
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    integer(int64), intent(out) :: bits
    logical, intent(out) :: is_known
    call inverse_power_of_2(type, n, bits, is_known)
    if (.not. is_known .and. inverts_divisors) call calculate_real(o_divide, type, one_of(type), n, bits, is_known)
  end subroutine find_inverse

  ! ------ Comparisons

  function is_comparison(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code >= o_equal .and. code <= o_greater_equal
  end function is_comparison

  function holds_for_equal(code) result(n)
    integer, intent(in) :: code
    integer(int64) :: n
    n = 0
    if (code == o_equal .or. code == o_less_equal .or. code == o_greater_equal) n = 1
  end function holds_for_equal

  function mirrored(code) result(other)              ! for operands in the other order
    integer, intent(in) :: code
    integer :: other
    other = code
    if (code == o_less) other = o_greater
    if (code == o_less_equal) other = o_greater_equal
    if (code == o_greater) other = o_less
    if (code == o_greater_equal) other = o_less_equal
  end function mirrored

  function opposite(code) result(other)
    integer, intent(in) :: code
    integer :: other
    select case (code)
    case (o_equal)
      other = o_not_equal
    case (o_not_equal)
      other = o_equal
    case (o_less)
      other = o_greater_equal
    case (o_less_equal)
      other = o_greater
    case (o_greater)
      other = o_less_equal
    case default
      other = o_less
    end select
  end function opposite

  ! ------ Values

  recursive function is_truth_within(v, depth) result(answer)         ! 0 or 1
    integer, intent(in) :: v, depth
    logical :: answer
    integer :: code
    code = code_of(v)
    answer = is_comparison(code) .and. lanes_of(v) == 0
    if (answer .or. depth == 0) return
    if (is_constant(v)) answer = .not. type_is_real(type_of(v)) .and. (n_of(v) == 0 .or. n_of(v) == 1)
    if (code /= o_and .and. code /= o_or .and. code /= o_xor .and. code /= c_select) return
    answer = is_truth_within(x_of(v), depth - 1)
    if (answer) answer = is_truth_within(y_of(v), depth - 1)
  end function is_truth_within

  function is_truth(v, type) result(answer)          ! with the width of this type
    integer, intent(in) :: v, type
    logical :: answer
    answer = type_of(v) == type .or. is_constant(v)
    if (answer) answer = is_truth_within(v, 2)
  end function is_truth

  ! The result of a comparison of x with n, if all numbers that x can be have the same one, otherwise -1. An end of a range that is
  ! endless says nothing
  function result_of(code, x, n, type) result(answer)
    integer, intent(in) :: code, x, type
    integer(int64), intent(in) :: n
    integer(int64) :: answer
    integer(int64) :: low, high
    logical :: is_below, is_above, is_within, is_outside
    answer = -1
    if (type_is_real(type)) return
    call range_of_type(type, low, high)
    if (n < low .or. n > high) return                ! a constant can have more bits than its type
    call find_range_as(x, type, 4, low, high)
    is_below = high < n                              ! x < n for all
    is_above = low > n
    is_within = high <= n .and. high /= endless      ! x <= n
    is_outside = low >= n .and. low /= -endless      ! x >= n
    select case (code)
    case (o_less)
      if (is_below) answer = 1
      if (is_outside) answer = 0
    case (o_less_equal)
      if (is_within) answer = 1
      if (is_above) answer = 0
    case (o_greater)
      if (is_above) answer = 1
      if (is_within) answer = 0
    case (o_greater_equal)
      if (is_outside) answer = 1
      if (is_below) answer = 0
    case default
      if (is_below .or. is_above) answer = 0
      if (is_within .and. is_outside) answer = 1
      if (code == o_not_equal .and. answer >= 0) answer = 1 - answer
    end select
  end function result_of

  function has_result(code, x, n, type) result(answer)
    integer, intent(in) :: code, x, type
    integer(int64), intent(in) :: n
    logical :: answer
    answer = result_of(code, x, n, type) >= 0
  end function has_result

  function is_truth_of_choice(v) result(answer)      ! 1 or 0, whichever a condition chooses
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (type_is_real(type_of(v)) .or. .not. is_constant(x_of(v)) .or. .not. is_constant(y_of(v))) return
    answer = min(n_of(x_of(v)), n_of(y_of(v))) == 0 .and. max(n_of(x_of(v)), n_of(y_of(v))) == 1
  end function is_truth_of_choice

  function never_negative(x, type) result(answer)    ! as a number of this type
    integer, intent(in) :: x, type
    logical :: answer
    integer(int64) :: low, high
    answer = .not. type_is_signed(type)
    if (answer) return
    call find_range_as(x, type, 4, low, high)
    answer = low >= 0
  end function never_negative

  function covers(mask, x) result(answer)            ! x has no other bits than the mask
    integer(int64), intent(in) :: mask
    integer, intent(in) :: x
    logical :: answer
    integer(int64) :: low, high, all
    answer = mask == -1
    if (answer) return
    call find_range(x, 4, low, high)
    if (low < 0 .or. high >= 4611686018427387904_int64) return
    all = 0
    do while (all < high)
      all = 2*all + 1
    end do
    answer = iand(mask, all) == all
  end function covers

end module value_facts
