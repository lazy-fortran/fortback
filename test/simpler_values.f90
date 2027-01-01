!> Operations within operations, with all types, constants at the ends of their ranges and unknown numbers: each has the same result
!> before and behind the rules. The results come from an interpreter that shares nothing with the optimiser
program test_simpler_values
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_signed, t_i8, t_i16, t_i32, t_i64, t_u8, t_u16, t_u32, t_u64, o_constant, o_load, o_add, &
                o_subtract, o_multiply, o_divide, o_remainder, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_negate, &
                o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal, o_convert, o_leading_zeros, operation_name
  use values, only: code_of, type_of, x_of, y_of, z_of, n_of, a_of, values_count, make_value, link_last, new_block, &
                    need_value_room, c_select, c_bits
  use simpler_values, only: find_simpler
  use constant_results, only: find_constant_result
  implicit none
  integer, parameter :: whole_types(8) = [t_i8, t_i16, t_i32, t_i64, t_u8, t_u16, t_u32, t_u64]
  integer, parameter :: shapes = 9
  integer(int64), parameter :: edges(*) = [0_int64, 1_int64, -1_int64, 2_int64, -2_int64, 3_int64, 7_int64, 8_int64, 10_int64, &
    31_int64, 63_int64, 100_int64, 127_int64, -128_int64, 255_int64, 32767_int64, 65535_int64, 65536_int64, -65536_int64, &
    1073741824_int64, 2147483647_int64, -2147483647_int64, -2147483648_int64, 4294967295_int64, 1099511627775_int64, &
    1152921504606846976_int64, huge(1_int64), -huge(1_int64) - 1_int64]
  integer(int64) :: unknown(3)                       ! the numbers that the loads find
  integer :: code, inner, shape, t, i, k, m, block, checked, changed, failed
  logical :: is_defined, is_in_range
  logical :: is_told(100, 100, 8) = .false.          ! one line for each pair of operations and type is enough
  call need_value_room(64)
  block = new_block()
  checked = 0
  changed = 0
  failed = 0
  do code = o_add, c_select
    if (.not. any(code == [o_add, o_subtract, o_multiply, o_divide, o_remainder, o_and, o_or, o_xor, o_shift_left, o_shift_right, &
                           o_negate, o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal, o_convert, c_bits, &
                           o_leading_zeros, c_select])) cycle
    do t = 1, size(whole_types)
      do inner = o_add, c_select
        if (.not. any(inner == [o_add, o_subtract, o_multiply, o_and, o_or, o_xor, o_shift_right, o_negate, o_equal, o_less, &
                                o_greater_equal, o_convert, c_bits, o_remainder, c_select])) cycle
        do shape = 1, shapes
          do i = 1, size(edges)
            do k = 1, size(edges)
              if (shape == 1 .and. k > 1) exit       ! no constant within
              call check((t), i, k)
            end do
          end do
        end do
      end do
    end do
  end do
  print '(a,i0,a,i0,a)', 'rules: ', checked, ' expressions, ', changed, ' of them simpler'
  if (failed > 0 .or. changed < checked/20) error stop 'a rule changes the result'

contains

  !> The outer operation with an inner one. x, y, z: loads, a, b: constants
  subroutine check(t, i, k)
    integer, intent(in) :: t, i, k
    integer :: type, within, x, y, z, a, b, p, v, w, m, from, last
    integer(int64) :: before, behind, n
    logical :: was_defined, was_in_range, is_known
    values_count = 0
    type = whole_types(t)
    within = type
    if (is_comparison(code) .or. code == o_convert .or. code == c_bits) within = whole_types(1 + mod(i + k + t, 8))
    if (code == c_bits) then
      if (type_bytes(within) /= type_bytes(type)) within = type
    end if
    if (code == o_leading_zeros) type = t_i64
    from = within
    x = load(within, 1)
    y = load(within, 2)
    z = load(within, 3)
    a = constant(within, edges(i))
    b = constant(within, edges(k))
    if (any(inner == [o_convert, c_bits]) .or. is_comparison(inner)) then
      from = whole_types(1 + mod(i + 3*k, 8))
      if (inner == c_bits .and. type_bytes(from) /= type_bytes(within)) from = within
      x = load(from, 1)
      y = load(from, 2)
      b = constant(from, edges(k))
      if (is_comparison(inner)) within = t_i32
    end if
    select case (shape)
    case (1, 3)
      p = operation(inner, within, x, y, z, from)
    case (2, 4, 5, 9)
      p = operation(inner, within, x, b, z, from)
    case default
      if (inner == o_shift_right) return
      p = operation(inner, within, b, y, z, from)
      if (any(inner == [o_add, o_multiply, o_and, o_or, o_xor, o_equal]) .and. shape > 5) return
    end select
    if (shape <= 3) then
      z = load(within, 3)
      if (shape == 3 .and. k > 1) z = load(within, 1 + mod(k, 2))
      v = operation(code, type, p, a, z, from_of(code, within))
      if (shape == 3) v = operation(code, type, p, z, a, from_of(code, within))
    else if (shape == 4 .or. shape == 6) then
      z = load(within, 1 + mod(k, 3))
      v = operation(code, type, z, p, z, from_of(code, within))
    else if (shape == 5 .or. shape == 7) then
      v = operation(code, type, p, load(within, 1 + mod(k, 3)), load(t_i32, 3), from_of(code, within))
    else if (shape == 8) then
      v = operation(code, type, p, constant(within, mod(edges(k), 2_int64)), operation(o_less, t_i32, x, y, 0, type_of(x)), &
                    from_of(code, within))
    else
      v = operation(code, type, p, operation(inner, within, x, load(type_of(x), 3), z, from), load(t_i32, 2), from_of(code, within))
    end if
    checked = checked + 1
    w = v
    last = v
    call find_constant_result(v, n, is_known)
    if (is_known) w = constant(type, n)
    if (.not. is_known) call find_simpler(v, w)
    if (w == v) return
    changed = changed + 1
    do m = 1, 12
      unknown = [edges(1 + mod(7*m + i, size(edges))), edges(1 + mod(5*m + k, size(edges))), edges(1 + mod(11*m + 3*i + k, size(edges)))]
      if (m > 8) unknown = iand(unknown, 255_int64)
      is_defined = .true.
      is_in_range = .true.
      before = result_of(v)
      was_defined = is_defined
      was_in_range = is_in_range
      if (.not. was_defined) cycle
      if (code == o_convert .and. .not. was_in_range) cycle    ! a sum with sign stays in its range
      behind = fitted(result_of(w), type)
      if (before == behind .and. is_defined) cycle
      failed = failed + 1
      if (.not. is_told(code, inner, t)) print '(3a,2i3,3a,3i3,4i22)', 'differs: ', trim(operation_name(min(code, 50))), ' ', code, type, ' of ', &
        trim(operation_name(min(inner, 50))), ' ', inner, within, shape, edges(i), edges(k), before, behind
      is_told(code, inner, t) = .true.
      exit
    end do
  end subroutine check

  function from_of(code, within) result(from)
    integer, intent(in) :: code, within
    integer :: from
    from = 0
    if (is_comparison(code) .or. code == o_convert .or. code == c_bits) from = within
  end function from_of

  function operation(code, type, x, y, z, from) result(v)
    integer, intent(in) :: code, type, x, y, z, from
    integer :: v
    v = make_value(code, type, x, y, 0_int64)
    if (any(code == [o_negate, o_convert, c_bits, o_leading_zeros])) y_of(v) = 0
    if (code == c_select) z_of(v) = z
    if (is_comparison(code)) type_of(v) = t_i32
    a_of(v) = from
    call link_last(block, v)
  end function operation

  function load(type, k) result(v)
    integer, intent(in) :: type, k
    integer :: v
    v = make_value(o_load, type, 0, 0, int(k, int64))
    call link_last(block, v)
  end function load

  function constant(type, n) result(v)
    integer, intent(in) :: type
    integer(int64), intent(in) :: n
    integer :: v
    v = make_value(o_constant, type, 0, 0, fitted(n, type))
    call link_last(block, v)
  end function constant

  ! ------ The interpreter

  elemental function is_comparison(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code >= o_equal .and. code <= o_greater_equal
  end function is_comparison

  function fitted(n, type) result(r)                 ! the number of this type with the same low bits, those with 32 bits as with sign
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    integer(int64) :: r
    integer :: bits
    bits = 8*type_bytes(type)
    r = n
    if (bits == 64) return
    r = ibits(n, 0, bits)
    if ((type_is_signed(type) .or. bits == 32) .and. btest(r, bits - 1)) r = r - 2_int64**bits
  end function fitted

  function proper(n, type) result(r)                 ! the number that the type means
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    integer(int64) :: r
    r = fitted(n, type)
    if (type == t_u32) r = ibits(n, 0, 32)
  end function proper

  recursive function result_of(v) result(r)
    integer, intent(in) :: v
    integer(int64) :: r, x, y
    integer :: type, from
    type = type_of(v)
    from = a_of(v)
    select case (code_of(v))
    case (o_constant)
      r = fitted(n_of(v), type)
      return
    case (o_load)
      r = fitted(unknown(n_of(v)), type)
      return
    case (c_select)
      if (result_of(z_of(v)) /= 0) r = result_of(x_of(v))
      if (result_of(z_of(v)) == 0) r = result_of(y_of(v))
      r = fitted(r, type)
      return
    case (c_bits)
      r = fitted(result_of(x_of(v)), type)
      return
    case (o_convert)
      r = fitted(proper(result_of(x_of(v)), from), type)
      return
    case (o_leading_zeros)
      r = leadz(result_of(x_of(v)))
      return
    end select
    x = result_of(x_of(v))
    y = 0
    if (y_of(v) > 0) y = result_of(y_of(v))
    r = 0
    if (is_comparison(code_of(v))) then
      x = proper(x, from)
      y = proper(y, from)
      if (from == t_u64) then
        x = ieor(x, ishft(1_int64, 63))
        y = ieor(y, ishft(1_int64, 63))
      end if
      if (code_of(v) == o_equal .and. x == y .or. code_of(v) == o_not_equal .and. x /= y .or. code_of(v) == o_less .and. x < y .or. &
          code_of(v) == o_less_equal .and. x <= y .or. code_of(v) == o_greater .and. x > y .or. &
          code_of(v) == o_greater_equal .and. x >= y) r = 1
      return
    end if
    x = proper(x, type)
    y = proper(y, type)
    select case (code_of(v))
    case (o_add)
      r = x + y
      if (type_bytes(type) < 8 .and. r /= proper(r, type)) is_in_range = .false.
    case (o_subtract)
      r = x - y
    case (o_multiply)
      r = x*y
    case (o_negate)
      r = -x
    case (o_and)
      r = iand(x, y)
    case (o_or)
      r = ior(x, y)
    case (o_xor)
      r = ieor(x, y)
    case (o_divide, o_remainder)
      if (y == 0 .or. y == -1 .and. x == -huge(x) - 1 .or. type == t_u64 .and. (x < 0 .or. y < 0)) then
        is_defined = .false.
      else if (code_of(v) == o_divide) then
        r = x/y
      else
        r = mod(x, y)
      end if
    case (o_shift_left, o_shift_right)
      if (y < 0 .or. y >= 8*type_bytes(type)) then
        is_defined = .false.
      else if (code_of(v) == o_shift_left) then
        r = shiftl(x, y)
      else if (type_is_signed(type)) then
        r = shifta(x, y)
      else
        r = shiftr(x, y)
      end if
    end select
    r = fitted(r, type)
  end function result_of

end program test_simpler_values
