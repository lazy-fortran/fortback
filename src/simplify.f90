! Simpler values: numbers calculated here, constants of a chain together at its end, equal values only once, unused ones gone.
module simplify
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: o_leading_zeros, &
                o_call, type_bytes, type_is_real, type_is_signed, t_none, t_i8, t_i16, t_i32, t_i64, t_u8, t_u16, t_u32, t_u64, &
                t_f32, t_f64, o_constant, o_address, o_procedure_address, o_local, o_parameter, o_load, o_store, o_add, &
                    o_subtract, &
                o_multiply, o_divide, o_remainder, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_negate, o_equal, &
                o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal, o_convert
  use values, only: values_count, block_count, code_of, type_of, x_of, y_of, z_of, index_of, n_of, a_of, block_of, next_of, &
                    same_as, operand, first_of, end_kind, end_value, to_1, to_2, final_value, make_value, link_before, link_first, &
                    order, unlink, grow, has_list, has_effect, is_pure, is_commutative, is_constant, is_short, resolve, &
                    only_variable_at, lanes_of, m_pure, c_phi, c_bits, c_select, c_rare, e_jump, e_branch, is_fused, c_splat, &
                    is_distant
  use edges, only: sequence, reached_count, dominates
  use fixed_data, only: find_fixed_number
  use processor, only: inverts_divisors
  use real_arithmetic, only: calculate_real, compare_reals, inverse_power_of_2
  use memory, only: open_memory, start_state, note_effect, leave_state, state, state_before, made_by, passes
  implicit none
  private
  public :: simplify_values, remove_unused, canonical, state_of, is_truth

  integer, allocatable :: bucket(:), bucket_next(:)
  integer :: buckets
  integer, allocatable :: waiting(:), is_used(:)     ! 1: used
  integer(int64), parameter :: calm = 1099511627776_int64        ! products and sums of smaller numbers stay in 64 bits
  logical :: is_changed

  integer, allocatable :: state_of(:)                ! of the memory that a load finds, as early as possible
  !$omp threadprivate(bucket, bucket_next, buckets, waiting, is_used, is_changed, state_of)

contains

  subroutine simplify_values(changed)
    logical, intent(out) :: changed
    integer :: i, b, v, next
    is_changed = .false.
    call open_buckets()
    call open_memory()
    do i = 1, reached_count
      b = sequence(i)
      call start_state(b)
      v = first_of(b)
      do while (v > 0)
        next = next_of(v)
        call resolve(v)
        call treat(v)
        call note_effect(v)
        v = next
      end do
      call leave_state(b)
      call simplify_end(b)
    end do
    do i = 1, reached_count                          ! phis have operands from blocks further down
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        call resolve(v)
        v = next_of(v)
      end do
    end do
    changed = is_changed
  end subroutine simplify_values

  subroutine open_buckets()
    integer :: i
    buckets = 256
    do while (buckets < values_count)
      buckets = 2*buckets
    end do
    call grow(bucket, buckets)
    do i = 1, buckets
      bucket(i) = 0
    end do
    call grow(bucket_next, values_count + 1)
  end subroutine open_buckets

  subroutine replace(v, w)                           ! by w
    integer, intent(in) :: v, w
    if (v == w) return
    same_as(v) = w
    call unlink(v)
    is_changed = .true.
  end subroutine replace

  recursive subroutine treat(v)                      ! v stands in its block and has final operands
    integer, intent(in) :: v
    integer :: w
    if (lanes_of(v) > 0) return
    if (code_of(v) == c_phi) then
      call treat_phi(v)
    else if (code_of(v) == o_load .or. code_of(v) == o_store) then
      call treat_access(v)
      if (code_of(v) == o_store) return
      w = simpler_load(v)
      if (w /= v) call replace(v, w)
      if (w == v) call treat_load(v)
    else if (code_of(v) == o_call .and. n_of(v) == m_pure) then
      call find_equal(v, w)
      call replace(v, w)
    else if (is_pure(code_of(v))) then
      w = simpler(v)
      if (w == v) call find_equal(v, w)
      call replace(v, w)
    end if
  end subroutine treat

  ! A new value in front of place, or an equal one that is there already
  recursive function build(code, type, x, y, n, a, place) result(w)
    integer, intent(in) :: code, type, x, y, a, place
    integer(int64), intent(in) :: n
    integer :: w, v, new_a
    new_a = a                                        ! a_of can move
    v = make_value(code, type, x, y, n)
    a_of(v) = new_a
    call link_before(v, place)
    call grow(bucket_next, values_count + 1)
    call treat(v)
    w = final_value(v)
  end function build

  recursive function build_constant(type, n, place) result(w)
    integer, intent(in) :: type, place
    integer(int64), intent(in) :: n
    integer :: w
    w = build(o_constant, type, 0, 0, n, 0, place)
  end function build_constant

  subroutine find_equal(v, w)                        ! w = v: there is none, and later ones find v
    integer, intent(in) :: v
    integer, intent(out) :: w
    integer :: place, k
    logical :: is_near, is_free
    place = code_of(v) + 64*type_of(v)               ! below 2**24 after each step, so that nothing overflows
    if (code_of(v) == o_call) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        place = iand(31*place + operand(k), 16777215)
      end do
    else
      place = iand(31*place + x_of(v), 16777215)
    end if
    place = iand(31*place + y_of(v), 16777215)
    place = iand(31*place + iand(a_of(v), 1048575), 16777215)
    place = iand(31*place + int(iand(n_of(v), 1048575_int64)), 16777215)
    is_near = .false.                                ! a register for the way through the procedure costs more than a new value
    if (code_of(v) == o_constant .and. .not. type_is_real(type_of(v))) is_near = .not. is_short(n_of(v))
    if (code_of(v) == o_address .or. code_of(v) == o_procedure_address) is_near = .true.
    if (is_near) place = iand(31*place + block_of(v), 16777215)
    if (code_of(v) == o_load) place = iand(31*place + state_of(v), 16777215)
    place = 1 + iand(place, buckets - 1)
    is_free = code_of(v) == o_local .or. code_of(v) == o_parameter .or. (code_of(v) == o_constant .and. .not. is_near)
    w = bucket(place)
    do while (w > 0)
      if (is_equal(v, w)) then
        if (is_distant(v) == 1) is_distant(w) = 1
        if (is_free .or. block_of(w) == block_of(v)) return
        if (.not. is_near) then
          if (dominates(block_of(w), block_of(v))) return
        end if
      end if
      w = bucket_next(w)
    end do
    bucket_next(v) = bucket(place)
    bucket(place) = v
    w = v
    if (.not. is_free .or. block_of(v) == order(1)) return
    call unlink(v)                                   ! it takes no register, so it can stand in front of everything
    call link_first(order(1), v)
  end subroutine find_equal

  function is_equal(v, w) result(answer)
    integer, intent(in) :: v, w
    logical :: answer
    integer :: k
    answer = code_of(v) == code_of(w) .and. type_of(v) == type_of(w) .and. y_of(v) == y_of(w) .and. a_of(v) == a_of(w) .and. &
             n_of(v) == n_of(w) .and. z_of(v) == z_of(w) .and. block_of(w) > 0
    if (.not. answer) return
    if (code_of(v) == o_call) then
      do k = 0, y_of(v) - 1
        if (operand(x_of(v) + k) /= operand(x_of(w) + k)) answer = .false.
      end do
      return
    end if
    answer = x_of(v) == x_of(w)
    if (.not. answer .or. code_of(v) /= o_load) return
    answer = state_of(v) == state_of(w)
  end function is_equal

  subroutine treat_phi(v)
    integer, intent(in) :: v
    integer :: k, w, x
    w = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      x = operand(k)
      if (x == v .or. x == w) cycle
      if (w > 0) then
        if (.not. (is_constant(x) .and. is_constant(w))) return
        if (n_of(x) /= n_of(w) .or. type_of(x) /= type_of(w)) return
        cycle
      end if
      w = x
    end do
    if (w == 0) return
    if (is_constant(w)) then                         ! it can stand in a block that does not lead here
      if (block_of(w) > 0) then
        if (.not. dominates(block_of(w), block_of(v))) return
      end if
    end if
    call replace(v, w)
  end subroutine treat_phi

  recursive subroutine treat_access(v)                         ! numbers of the address go into the instruction
    integer, intent(in) :: v
    integer :: x, k
    x = x_of(v)
    do while (code_of(x) == o_add)
      if (.not. is_constant(y_of(x))) return
      if (.not. is_calm(n_of(y_of(x)))) return
      if (abs(n_of(y_of(x)) + n_of(v)) > 1073741824_int64) return
      n_of(v) = n_of(v) + n_of(y_of(x))
      x = x_of(x)
      x_of(v) = x
      is_changed = .true.
    end do
    if (code_of(x) /= o_local .or. a_of(x) > 0) return
    k = only_variable_at(n_of(x) + n_of(v))          ! a variable of the host in an inner procedure read in its place
    if (k == 0) return
    k = build(o_local, type_of(x), 0, 0, n_of(x) + n_of(v), k, v)
    x_of(v) = k
    n_of(v) = 0
    is_changed = .true.
  end subroutine treat_access

  recursive subroutine treat_load(v)                 ! a value that a store wrote or another load found is known
    integer, intent(in) :: v
    integer :: s, c, step, w
    s = state
    do step = 1, 40
      c = made_by(s)
      if (c > 0) then
        if (code_of(c) == o_store .and. lanes_of(c) == 0) then
          if (x_of(c) == x_of(v) .and. n_of(c) == n_of(v) .and. is_same_kind(type_of(c), type_of(v))) then
            w = y_of(c)
            call replace(v, w)
            return
          end if
        end if
      end if
      if (.not. passes(s, v)) exit
      s = state_before(s)
    end do
    call grow(state_of, values_count + 1)
    state_of(v) = s
    call find_equal(v, w)
    call replace(v, w)
  end subroutine treat_load

  function is_same_kind(a, b) result(answer)         ! types whose numbers stand in a register as they stand in memory
    integer, intent(in) :: a, b
    logical :: answer
    answer = type_bytes(a) == type_bytes(b) .and. type_bytes(a) >= 4 .and. (type_is_real(a) .eqv. type_is_real(b))
  end function is_same_kind

  ! So many of the lowest binary digits can differ from 0
  recursive function digits_of(v, depth) result(count)
    integer, intent(in) :: v, depth
    integer :: count, all_digits, x, y
    integer(int64) :: n
    all_digits = 32
    if (type_bytes(type_of(v)) == 8) all_digits = 64
    count = all_digits
    if (type_is_real(type_of(v)) .or. depth == 0) return
    select case (code_of(v))
    case (o_constant)
      n = n_of(v)
      if (n < 0) return
      count = 0
      do while (n > 0)
        n = n/2
        count = count + 1
      end do
    case (o_and)
      x = digits_of(x_of(v), depth - 1)
      y = digits_of(y_of(v), depth - 1)
      count = min(x, y)
    case (o_or, o_xor)
      x = digits_of(x_of(v), depth - 1)
      y = digits_of(y_of(v), depth - 1)
      count = max(x, y)
    case (o_add)
      x = digits_of(x_of(v), depth - 1)
      y = digits_of(y_of(v), depth - 1)
      count = min(max(x, y) + 1, all_digits)
    case (o_multiply)
      x = digits_of(x_of(v), depth - 1)
      y = digits_of(y_of(v), depth - 1)
      count = min(x + y, all_digits)
    case (o_shift_right)
      if (.not. is_constant(y_of(v))) return
      if (n_of(y_of(v)) < 0 .or. n_of(y_of(v)) >= all_digits .or. type_bytes(type_of(v)) < 4) return
      x = digits_of(x_of(v), depth - 1)
      if (type_is_signed(type_of(v)) .and. x == all_digits) return
      count = max(x - int(n_of(y_of(v))), 0)
    case (o_load)
      if (type_of(v) == t_u8) count = 8
      if (type_of(v) == t_u16) count = 16
    case (o_convert)
      if (type_is_real(a_of(v)) .or. type_bytes(type_of(v)) < 4) return
      x = digits_of(x_of(v), depth - 1)
      if (type_is_signed(a_of(v)) .and. x >= 8*type_bytes(a_of(v))) return
      if (type_bytes(a_of(v)) < 4) return
      count = min(x, all_digits)
    end select
    if (code_of(v) >= o_equal .and. code_of(v) <= o_greater_equal) count = 1
  end function digits_of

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

  function zeros_before(n) result(count)             ! in front of the first bit that is 1, of 64
    integer(int64), intent(in) :: n
    integer(int64) :: count
    count = 0
    do while (count < 64 .and. ishft(n, int(count)) >= 0)
      count = count + 1
    end do
  end function zeros_before

  recursive function simpler(v) result(w)            ! w = v: v itself, which can have changed
    integer, intent(in) :: v
    integer :: w, k, code, type
    w = v
    code = code_of(v)
    type = type_of(v)
    if (code == o_constant) then
      if (.not. type_is_real(type)) n_of(v) = canonical(type, n_of(v))
      return
    end if
    if (code == o_convert) then
      w = simpler_convert(v)
      return
    end if
    if (code == c_bits) then
      if (is_constant(x_of(v))) then
        w = build_constant(type, n_of(x_of(v)), v)
      else if (code_of(x_of(v)) == c_bits) then
        if (a_of(x_of(v)) == type) w = x_of(x_of(v))
      end if
      return
    end if
    if (code == c_select) then
      if (x_of(v) == y_of(v)) w = x_of(v)
      if (.not. is_constant(z_of(v))) then
        if (w == v .and. lanes_of(v) == 0) w = simpler_choice(v)
        return
      end if
      w = x_of(v)
      if (n_of(z_of(v)) == 0) w = y_of(v)
      return
    end if
    if (code == c_rare) then
      call simplify_rare(v, w)
      return
    end if
    if (code == o_leading_zeros) then
      if (is_constant(x_of(v))) w = build_constant(type, zeros_before(n_of(x_of(v))), v)
      return
    end if
    if (code < o_add .or. code > o_greater_equal) return
    if (code >= o_equal) then
      w = simpler_compare(v)
      return
    end if
    if (type_is_real(type)) then
      w = simpler_real(v)
      return
    end if
    if (code == o_negate) then
      if (is_constant(x_of(v))) then
        if (is_calm(n_of(x_of(v)))) w = build_constant(type, -n_of(x_of(v)), v)
      end if
      return
    end if
    if (is_commutative(code) .and. is_constant(x_of(v)) .and. .not. is_constant(y_of(v))) then
      k = x_of(v)
      x_of(v) = y_of(v)
      y_of(v) = k
    end if
    if (is_constant(y_of(v))) then
      w = with_number(v)
      if (w /= v) return
    end if
    if (code_of(v) == o_add .or. code_of(v) == o_subtract) w = simpler_sum(v)
  end function simpler

  recursive function simpler_choice(v) result(w)     ! between truths: z .and. x, or z .or. y. Lanes of truths know these
    integer, intent(in) :: v
    integer :: w, x, y, z
    w = v
    x = x_of(v)
    y = y_of(v)
    z = z_of(v)
    if (type_of(z) /= type_of(v) .or. .not. is_truth(z, 2)) return
    if (is_constant(y) .and. is_truth(x, 2)) then
      if (n_of(y) == 0) w = build(o_and, (type_of(v)), z, x, 0_int64, 0, v)
    else if (is_constant(x) .and. is_truth(y, 2)) then
      if (n_of(x) == 1) w = build(o_or, (type_of(v)), z, y, 0_int64, 0, v)
    end if
  end function simpler_choice

  recursive function is_truth(v, depth) result(answer)         ! 0 or 1
    integer, intent(in) :: v, depth
    logical :: answer
    integer :: code
    code = code_of(v)
    answer = code >= o_equal .and. code <= o_greater_equal .and. lanes_of(v) == 0
    if (answer .or. depth == 0) return
    if (is_constant(v)) answer = .not. type_is_real(type_of(v)) .and. (n_of(v) == 0 .or. n_of(v) == 1)
    if (code /= o_and .and. code /= o_or .and. code /= o_xor .and. code /= c_select) return
    answer = is_truth(x_of(v), depth - 1)
    if (answer) answer = is_truth(y_of(v), depth - 1)
  end function is_truth

  subroutine simplify_rare(v, w)                     ! the condition as a comparison, n tells its meaning
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: z
    logical :: is_turned
    z = z_of(v)
    if (is_constant(z)) then
      if (n_of(z) == 0 .and. n_of(v) == 0) w = x_of(v)
      if (n_of(z) /= 0 .and. n_of(v) == 1) w = x_of(v)
      return
    end if
    if (.not. is_constant(y_of(z))) return
    is_turned = code_of(z) == o_xor .and. n_of(y_of(z)) == 1
    if (is_turned) is_turned = code_of(x_of(z)) >= o_equal .and. code_of(x_of(z)) <= o_greater_equal
    if (code_of(z) == o_equal .and. .not. type_is_real(a_of(z))) is_turned = n_of(y_of(z)) == 0
    if (.not. is_turned) return
    z_of(v) = x_of(z)
    n_of(v) = 1 - n_of(v)
    is_changed = .true.
  end subroutine simplify_rare

  recursive function simpler_load(v) result(w)                 ! from a table that no program changes
    integer, intent(in) :: v
    integer :: w, x
    integer(int64) :: n
    logical :: is_known
    w = v
    x = x_of(v)
    if (code_of(x) /= o_address .or. lanes_of(v) > 0) return
    call find_fixed_number((a_of(x)), n_of(x) + n_of(v), (type_of(v)), n, is_known)
    if (is_known) w = build_constant((type_of(v)), n, v)
  end function simpler_load

  function one_of(type) result(bits)
    integer, intent(in) :: type
    integer(int64) :: bits
    bits = ishft(1023_int64, 52)
    if (type == t_f32) bits = 1065353216
  end function one_of

  ! x + (-y) = x - y and x - (-y) = x + y, with the same rounding. Only in lanes: a single -y often has x + (-y) and x - (-y) behind it
  ! and is one of two parts that bundles.f90 joins
  recursive function without_negative(v) result(w)
    integer, intent(in) :: v
    integer :: w, x, y, other
    w = v
    x = x_of(v)
    y = y_of(v)
    if (n_of(v) == is_fused) return
    other = o_subtract
    if (code_of(v) == o_subtract) other = o_add
    if (is_negative(y)) then
      w = build(other, (type_of(v)), x, y_of(y), (n_of(v)), 0, v)
    else if (is_negative(x) .and. code_of(v) == o_add) then
      w = build(o_subtract, (type_of(v)), y, y_of(x), (n_of(v)), 0, v)
    end if
  end function without_negative

  function is_negative(v) result(answer)             ! -0 - x
    integer, intent(in) :: v
    logical :: answer
    integer :: x
    answer = .false.
    if (code_of(v) /= o_subtract .or. lanes_of(v) == 0) return
    x = x_of(v)
    if (code_of(x) /= c_splat) return
    x = x_of(x)
    if (code_of(x) /= o_constant) return
    if (type_of(x) == t_f64) answer = n_of(x) == ishft(1_int64, 63)
    if (type_of(x) == t_f32) answer = n_of(x) == 2147483648_int64
  end function is_negative

  recursive function simpler_real(v) result(w)
    integer, intent(in) :: v
    integer :: w, k, code, type
    integer(int64) :: n
    logical :: is_known
    w = v
    code = code_of(v)
    type = type_of(v)
    if (code == o_negate) then
      if (is_constant(x_of(v)) .and. type == t_f64) w = build_constant(type, ieor(n_of(x_of(v)), ishft(1_int64, 63)), v)
      if (is_constant(x_of(v)) .and. type == t_f32) w = build_constant(type, ieor(n_of(x_of(v)), 2147483648_int64), v)
      return
    end if
    if (lanes_of(v) > 0 .and. (code == o_add .or. code == o_subtract)) then
      w = without_negative(v)
      if (w /= v) return
    end if
    if (is_constant(x_of(v)) .and. .not. is_constant(y_of(v)) .and. (code == o_multiply .or. code == o_add)) then
      k = x_of(v)                                    ! numbers stand second, so that equal operations look the same
      x_of(v) = y_of(v)
      y_of(v) = k
    end if
    if (.not. is_constant(y_of(v))) return
    if (is_constant(x_of(v))) then
      if (n_of(v) == is_fused) return                ! the product would get a rounding of its own
      call calculate_real(code, type, (n_of(x_of(v))), (n_of(y_of(v))), n, is_known)
      if (is_known) w = build_constant(type, n, v)
      return
    end if
    if (code /= o_multiply .and. code /= o_divide) return
    if (is_one(y_of(v))) then
      w = x_of(v)
    else if (code == o_divide) then
      call inverse_power_of_2(type, (n_of(y_of(v))), n, is_known)
      if (.not. is_known .and. inverts_divisors) call calculate_real(o_divide, type, one_of(type), (n_of(y_of(v))), n, is_known)
      if (is_known) w = build(o_multiply, type, x_of(v), build_constant(type, n, v), 0_int64, 0, v)
    end if
  end function simpler_real

  function is_one(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = n_of(v) == one_of((type_of(v)))
  end function is_one

  ! The second operand is a number
  recursive function with_number(v) result(w)
    integer, intent(in) :: v
    integer :: w, x, type, code
    integer(int64) :: c, d
    logical :: is_known
    w = v
    x = x_of(v)
    type = type_of(v)
    code = code_of(v)
    c = n_of(y_of(v))
    if (is_constant(x)) then
      call calculate(code, type, n_of(x), c, d, is_known)
      if (is_known) w = build_constant(type, d, v)
      if (is_known) return
    end if
    if (.not. is_calm(c)) return
    select case (code)
    case (o_subtract)
      w = build(o_add, type, x, build_constant(type, -c, v), 0_int64, 0, v)
    case (o_add)
      if (c == 0) then
        w = x
      else if (code_of(x) == o_add) then
        if (.not. is_constant(y_of(x))) return
        if (.not. is_calm(n_of(y_of(x)))) return
        w = build(o_add, type, x_of(x), build_constant(type, c + n_of(y_of(x)), v), 0_int64, 0, v)
      else if (code_of(x) == o_local .or. code_of(x) == o_address .or. code_of(x) == o_parameter) then
        if (abs(n_of(x) + c) > 1073741824_int64) return
        w = a_of(x)
        if (code_of(x) == o_local .and. w == 0) w = only_variable_at(n_of(x) + c)
        w = build(code_of(x), type_of(x), 0, 0, n_of(x) + c, w, v)
      end if
    case (o_multiply)
      if (c == 1) then
        w = x
      else if (c == 0) then
        w = y_of(v)
      else if (code_of(x) == o_multiply .or. code_of(x) == o_add) then
        if (.not. is_constant(y_of(x))) return
        d = n_of(y_of(x))
        if (.not. is_short(c) .or. .not. is_short(d)) return
        if (code_of(x) == o_multiply) then
          w = build(o_multiply, type, x_of(x), build_constant(type, c*d, v), 0_int64, 0, v)
        else
          w = build(o_multiply, type, x_of(x), y_of(v), 0_int64, 0, v)
          w = build(o_add, type, w, build_constant(type, c*d, v), 0_int64, 0, v)
        end if
      else if (is_from_number(x)) then
        d = n_of(x_of(x))
        if (.not. is_short(c) .or. .not. is_short(d)) return
        w = build(o_multiply, type, y_of(x), y_of(v), 0_int64, 0, v)
        w = build(o_subtract, type, build_constant(type, c*d, v), w, 0_int64, 0, v)
      end if
    case (o_divide)
      if (c == 1) w = x
      if (c == -1 .and. type_is_signed(type)) w = build(o_negate, type, x, 0, 0_int64, 0, v)
      if (c > 1) call divide_by_number(v, x, c, w)
    case (o_remainder)
      if (c == -1 .and. type_is_signed(type)) w = build_constant(type, 0_int64, v)
      if (c <= 1) return
      if (digits_of(x, 4) < 8*type_bytes(type) .and. power_of(c) > 0) then
        w = build(o_and, type, x, build_constant(type, c - 1, v), 0_int64, 0, v)
        return
      end if
      call divide_by_number(v, x, c, w)
      if (w == v) return
      w = build(o_multiply, type, w, y_of(v), 0_int64, 0, v)
      w = build(o_subtract, type, x, w, 0_int64, 0, v)
    case (o_and)
      if (c == 0) then
        w = y_of(v)
      else if (c == -1 .or. covers(c, digits_of(x, 4))) then
        w = x
      else if (code_of(x) == o_and) then
        if (is_constant(y_of(x))) w = build(o_and, type, x_of(x), build_constant(type, iand(c, n_of(y_of(x))), v), 0_int64, 0, v)
      end if
    case (o_or, o_xor)
      if (c == 0) then
        w = x
      else if (c == 1 .and. code == o_xor .and. code_of(x) >= o_equal .and. code_of(x) <= o_greater_equal) then
        if (.not. type_is_real(a_of(x))) w = build(opposite(code_of(x)), t_i32, x_of(x), y_of(x), 0_int64, a_of(x), v)
      end if
    case (o_shift_left)
      if (c == 0) then
        w = x
      else if (c > 0 .and. c < 31 .and. type_bytes(type) >= 4) then
        w = build(o_multiply, type, x, build_constant(type, ishft(1_int64, int(c)), v), 0_int64, 0, v)
      end if
    case (o_shift_right)
      if (c == 0) w = x
    end select
  end function with_number

  function power_of(n) result(p)                     ! n = 2**p, or -1
    integer(int64), intent(in) :: n
    integer :: p
    do p = 0, 40
      if (ishft(1_int64, p) == n) return
    end do
    p = -1
  end function power_of

  ! x/c for c > 1 without a division (Granlund and Montgomery 1994): multiplied by a little more than 2**(31 + p)/c,
  ! where c <= 2**p. Rounded down, negative numbers get 1 more. w = v: it stays a division
  recursive subroutine divide_by_number(v, x, c, w)
    integer, intent(in) :: v, x
    integer(int64), intent(in) :: c
    integer, intent(inout) :: w
    integer :: type, p, bits, y, sign, plain
    integer(int64) :: factor
    logical :: is_negative
    type = type_of(v)
    if (type_bytes(type) < 4) return
    bits = 8*type_bytes(type)
    is_negative = type_is_signed(type)               ! perhaps
    if (is_negative) is_negative = digits_of(x, 4) >= bits
    p = power_of(c)
    if (p > 0 .and. p < bits - 1) then
      y = x
      if (is_negative) then
        plain = t_u32                                ! c - 1 if x is negative, otherwise 0: the sign p times, moved down
        if (bits == 64) plain = t_u64
        y = x
        if (p > 1) y = build(o_shift_right, type, x, build_constant(type, int(p - 1, int64), v), 0_int64, 0, v)
        y = build(o_shift_right, plain, y, build_constant(plain, int(bits - p, int64), v), 0_int64, 0, v)
        y = build(o_add, type, x, y, 0_int64, 0, v)
      end if
      w = build(o_shift_right, type, y, build_constant(type, int(p, int64), v), 0_int64, 0, v)
      return
    end if
    if (type /= t_i32 .or. c > 2147483647_int64) return
    p = 1
    do while (ishft(1_int64, p) < c)
      p = p + 1
    end do
    factor = ishft(1_int64, 31 + p)/c + 1
    y = build(o_convert, t_i64, x, 0, 0_int64, t_i32, v)
    sign = 0
    if (is_negative) sign = build(o_shift_right, t_i64, y, build_constant(t_i64, 63_int64, v), 0_int64, 0, v)
    y = build(o_multiply, t_i64, y, build_constant(t_i64, factor, v), 0_int64, 0, v)
    y = build(o_shift_right, t_i64, y, build_constant(t_i64, int(31 + p, int64), v), 0_int64, 0, v)
    if (is_negative) y = build(o_subtract, t_i64, y, sign, 0_int64, 0, v)
    w = build(o_convert, type, y, 0, 0_int64, t_i64, v)
  end subroutine divide_by_number

  function covers(mask, digits) result(answer)       ! all of these lowest digits
    integer(int64), intent(in) :: mask
    integer, intent(in) :: digits
    logical :: answer
    integer(int64) :: all
    answer = .false.
    if (digits > 62) return
    all = ishft(1_int64, digits) - 1
    answer = iand(mask, all) == all
  end function covers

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
    end select
    if (is_known) r = canonical(type, r)
  end subroutine calculate

  ! Numbers within a sum come to its end, where the address of a load can take them
  recursive function simpler_sum(v) result(w)
    integer, intent(in) :: v
    integer :: w, x, y, type, other
    integer(int64) :: c
    w = v
    type = type_of(v)
    x = x_of(v)
    y = y_of(v)
    if (x == y .and. code_of(v) == o_subtract) then
      w = build_constant(type, 0_int64, v)
      return
    end if
    if (code_of(v) == o_subtract) then
      w = without_common(v)
      if (w /= v) return
    end if
    if (code_of(x) == o_add) then
      if (is_constant(y_of(x)) .and. .not. is_constant(y)) then
        w = build(code_of(v), type, x_of(x), y, 0_int64, 0, v)
        w = build(o_add, type, w, y_of(x), 0_int64, 0, v)
        return
      end if
    end if
    if (code_of(y) == o_add) then
      if (.not. is_constant(y_of(y)) .or. is_constant(x)) return
      c = n_of(y_of(y))
      if (.not. is_calm(c)) return
      if (code_of(v) == o_subtract) c = -c
      w = build(code_of(v), type, x, x_of(y), 0_int64, 0, v)
      w = build(o_add, type, w, build_constant(type, c, v), 0_int64, 0, v)
      return
    end if
    if (is_from_number(y)) then                      ! x + (c - z) = (x - z) + c
      c = n_of(x_of(y))
      if (code_of(v) == o_subtract) c = -c
      if (is_constant(x)) return
      other = o_subtract
      if (code_of(v) == o_subtract) other = o_add
      w = build(other, type, x, y_of(y), 0_int64, 0, v)
      w = build(o_add, type, w, build_constant(type, c, v), 0_int64, 0, v)
    else if (is_from_number(x) .and. code_of(v) == o_add) then
      c = n_of(x_of(x))
      if (is_constant(y)) then
        if (.not. is_calm(n_of(y))) return
        w = build(o_subtract, type, build_constant(type, c + n_of(y), v), y_of(x), 0_int64, 0, v)
      else
        w = build(o_subtract, type, y, y_of(x), 0_int64, 0, v)
        w = build(o_add, type, w, build_constant(type, c, v), 0_int64, 0, v)
      end if
    end if
  end function simpler_sum

  recursive function without_common(v) result(w)     ! (p + x) - (p + y) = x - y, the distance of two places in one array
    integer, intent(in) :: v
    integer :: w, x, y, a, b, c, d
    w = v
    x = x_of(v)
    y = y_of(v)
    if (type_bytes(type_of(v)) /= 8 .or. code_of(x) /= o_add .or. is_constant(y)) return
    a = x_of(x)
    b = y_of(x)
    if (a == y) w = b
    if (b == y) w = a
    if (w /= v .or. code_of(y) /= o_add) return
    c = x_of(y)
    d = y_of(y)
    if (a == c) w = build(o_subtract, (type_of(v)), b, d, 0_int64, 0, v)
    if (a == d .and. w == v) w = build(o_subtract, (type_of(v)), b, c, 0_int64, 0, v)
    if (b == c .and. w == v) w = build(o_subtract, (type_of(v)), a, d, 0_int64, 0, v)
    if (b == d .and. w == v) w = build(o_subtract, (type_of(v)), a, c, 0_int64, 0, v)
  end function without_common

  function is_from_number(v) result(answer)          ! c - z with 64 bits. Shorter sums must not leave their range on the way
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (code_of(v) /= o_subtract .or. type_bytes(type_of(v)) /= 8 .or. type_is_real(type_of(v))) return
    if (.not. is_constant(x_of(v)) .or. is_constant(y_of(v))) return
    answer = is_calm(n_of(x_of(v)))
  end function is_from_number

  recursive function simpler_convert(v) result(w)
    integer, intent(in) :: v
    integer :: w, from, to, x
    integer(int64) :: n
    logical :: is_known
    w = v
    from = a_of(v)
    to = type_of(v)
    x = x_of(v)
    if (from == to) then
      w = x
      return
    end if
    if (type_is_real(from)) return
    if (type_is_real(to)) then
      if (.not. is_constant(x) .or. .not. type_is_signed(from)) return
      call real_bits(to, n_of(x), n, is_known)
      if (is_known) w = build_constant(to, n, v)
      return
    end if
    if (is_constant(x)) then
      n = n_of(x)
      if (from == t_u32) n = iand(n, 4294967295_int64)
      w = build_constant(to, n, v)
      return
    end if
    if (type_bytes(from) == type_bytes(to) .and. type_bytes(to) >= 4) then
      w = x
      return
    end if
    if (type_bytes(from) < 4 .and. type_bytes(to) == 4) then
      w = x                                          ! the register holds it with 32 bits already
      return
    end if
    if (code_of(x) == o_convert) then
      if (.not. type_is_real(a_of(x)) .and. type_bytes(from) >= type_bytes(to)) then
        w = build(o_convert, to, x_of(x), 0, 0_int64, a_of(x), v)
        return
      end if
    end if
    if (type_bytes(to) == 8) then
      if (type_bytes(from) < 4) then
        a_of(v) = t_i32
        from = t_i32
      end if
      if (from == t_i32 .and. code_of(x) == o_add .and. type_of(x) == t_i32) then      ! a sum with sign stays in its range
        if (is_constant(y_of(x))) then
          if (n_of(y_of(x)) >= -65536 .and. n_of(y_of(x)) <= 65536) then
            w = build(o_convert, to, x_of(x), 0, 0_int64, from, v)
            w = build(o_add, to, w, build_constant(to, n_of(y_of(x)), v), 0_int64, 0, v)
          end if
        end if
      end if
    end if
  end function simpler_convert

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

  recursive function simpler_compare(v) result(w)
    integer, intent(in) :: v
    integer :: w, x, y, k
    integer(int64) :: a, b
    logical :: holds, is_known
    w = v
    if (type_is_real(a_of(v))) then
      if (.not. is_constant(x_of(v)) .or. .not. is_constant(y_of(v))) return
      call compare_reals((a_of(v)), (n_of(x_of(v))), (n_of(y_of(v))), k, is_known)
      if (.not. is_known) return
      call decide(code_of(v), int(k, int64), 0_int64, holds)
      w = build_truth(holds, v)
      return
    end if
    if (is_constant(x_of(v)) .and. .not. is_constant(y_of(v))) then
      k = x_of(v)
      x_of(v) = y_of(v)
      y_of(v) = k
      code_of(v) = mirrored(code_of(v))
    end if
    x = x_of(v)
    y = y_of(v)
    if (x == y) then
      k = 0
      if (code_of(v) == o_equal .or. code_of(v) == o_less_equal .or. code_of(v) == o_greater_equal) k = 1
      w = build_constant(t_i32, int(k, int64), v)
      return
    end if
    if (.not. is_constant(y)) return
    b = n_of(y)
    if (is_constant(x)) then
      a = n_of(x)
      if (a_of(v) == t_u64 .and. (a < 0 .or. b < 0)) return
      if (a_of(v) == t_u32) a = iand(a, 4294967295_int64)
      if (a_of(v) == t_u32) b = iand(b, 4294967295_int64)
      call decide(code_of(v), a, b, holds)
      w = build_truth(holds, v)
      return
    end if
    if (code_of(x) >= o_equal .and. code_of(x) <= o_greater_equal .and. b == 0) then
      if (code_of(v) == o_not_equal) then
        w = x
      else if (code_of(v) == o_equal .and. .not. type_is_real(a_of(x))) then
        w = build(opposite(code_of(x)), t_i32, x_of(x), y_of(x), 0_int64, a_of(x), v)
      end if
    else if (code_of(x) == o_convert .and. a_of(v) == t_i64 .and. is_short(b)) then
      if (a_of(x) == t_i32) then
        w = build(code_of(v), t_i32, x_of(x), build_constant(t_i32, b, v), 0_int64, t_i32, v)
      end if
    end if
  end function simpler_compare

  subroutine decide(code, a, b, holds)
    integer, intent(in) :: code
    integer(int64), intent(in) :: a, b
    logical, intent(out) :: holds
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
  end subroutine decide

  function build_truth(holds, v) result(w)
    logical, intent(in) :: holds
    integer, intent(in) :: v
    integer :: w, k
    k = 0
    if (holds) k = 1
    w = build_constant(t_i32, int(k, int64), v)
  end function build_truth

  subroutine simplify_end(b)
    integer, intent(in) :: b
    integer :: v, k
    end_value(b) = final_value(end_value(b))
    if (end_kind(b) /= e_branch) return
    v = end_value(b)
    do while (code_of(v) == o_equal .or. code_of(v) == o_not_equal .or. code_of(v) == o_xor)
      if (code_of(v) == o_xor) then                  ! the opposite of a condition, or a comparison of it with 0
        if (.not. is_opposite(v)) exit
      else
        if (.not. is_constant(y_of(v)) .or. type_is_real(a_of(v))) exit
        if (n_of(y_of(v)) /= 0 .or. type_bytes(a_of(v)) /= 4) exit
      end if
      if (code_of(v) /= o_not_equal) then
        k = to_1(b)
        to_1(b) = to_2(b)
        to_2(b) = k
      end if
      v = x_of(v)
      end_value(b) = v
      is_changed = .true.
    end do
    if (.not. is_constant(v)) return
    if (n_of(v) == 0) to_1(b) = to_2(b)
    end_kind(b) = e_jump
    end_value(b) = 0
    is_changed = .true.
  end subroutine simplify_end

  function is_opposite(v) result(answer)             ! v = x ^ 1 of a comparison x
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (.not. is_constant(y_of(v)) .or. lanes_of(v) > 0) return
    if (n_of(y_of(v)) == 1) answer = code_of(x_of(v)) >= o_equal .and. code_of(x_of(v)) <= o_greater_equal
  end function is_opposite

  ! ------ Unused values

  subroutine remove_unused()
    integer :: i, b, v, next, count, k
    call grow(waiting, values_count + 1)
    call grow(is_used, values_count + 1)
    do i = 1, values_count
      is_used(i) = 0
    end do
    count = 0
    do i = 1, reached_count
      b = sequence(i)
      v = first_of(b)
      do while (v > 0)
        call resolve(v)
        if (has_effect(code_of(v))) then
          is_used(v) = 1
          count = count + 1
          waiting(count) = v
        end if
        v = next_of(v)
      end do
      end_value(b) = final_value(end_value(b))
      call note(end_value(b), count)
    end do
    do while (count > 0)
      v = waiting(count)
      count = count - 1
      if (has_list(code_of(v))) then
        do k = x_of(v), x_of(v) + y_of(v) - 1
          call note((operand(k)), count)
        end do
      else
        call note((x_of(v)), count)
        call note((y_of(v)), count)
      end if
      call note((z_of(v)), count)
      call note((index_of(v)), count)
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (is_used(v) == 0) call unlink(v)
        v = next
      end do
    end do
  end subroutine remove_unused

  subroutine note(v, count)
    integer, intent(in) :: v
    integer, intent(inout) :: count
    if (v == 0) return
    if (is_used(v) == 1) return
    is_used(v) = 1
    count = count + 1
    waiting(count) = v
  end subroutine note

end module simplify
