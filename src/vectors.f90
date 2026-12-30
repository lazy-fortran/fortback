! Loops whose rounds do not depend on each other do several rounds at once, see docs/optimiser.md.
!
! A loop of one block that counts its rounds down gets a second one in front of it, which handles as many elements at once as fit
! into 32 bytes. What is left goes through the loop as it was. Each number gets as few bytes as it needs: often the range of the
! operands shows that 16 or 32 bits are enough, although the program calculates with 64.
module vectors
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: t_f32, type_bytes, type_is_real, type_is_signed, t_none, t_i8, t_i16, t_i32, t_i64, t_u8, t_u32, t_u64, &
                o_constant, o_address, o_procedure_address, o_local, o_parameter, o_load, o_store, o_add, o_subtract, o_multiply, &
                o_divide, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_equal, o_not_equal, &
                o_greater_equal, o_greater, o_less, o_less_equal, o_convert, o_square_root, o_negate, &
                o_call
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, a_of, n_of, block_of, next_of, before_of, operand, &
                    operand_from, order, order_count, first_of, last_of, end_kind, end_value, to_1, to_2, has_list, new_block, &
                    new_operands, make_value, link_last, link_before, unlink, same_as, final_value, is_constant, grow, &
                    grow_long, fact_of, lanes_of, wide_name, wide_used, &
                    c_phi, c_bits, c_select, c_splat, c_reduce, c_wide, c_quiet, c_wide_call, c_second, &
                    wide_form, m_pure, e_jump, e_branch
  use edges, only: sequence, reached_count, loop_head, add_from, add_operand, dominates
  use loops, only: front_of
  use memory, only: are_distinct, is_named
  use processor, only: has_avx2, has_free_sums
  implicit none
  private
  public :: make_vectors, call_in_registers

  integer, parameter :: widest = 32                  ! bytes of a register
  integer, parameter :: r_other = 0, r_fixed = 1, r_linear = 2, r_vector = 3, r_mask = 4, r_control = 5, r_sum = 6
  integer, allocatable :: role(:), need(:), lane(:)  ! need: lowest bits that others look at, for a mask bytes. lane: bytes of one
  integer(int64), allocatable :: stride(:)           ! of a linear value: how much it grows in a round
  integer, allocatable :: twin(:), wide(:)           ! of a value of the loop: the scalar and the vector value in the new one
  integer, allocatable :: uses(:), inner(:)
  integer, allocatable :: last_value(:)              ! of a linear phi: behind the new loop
  integer, allocatable :: kept(:)                    ! of a fixed value of the loop: the one made in front of the new loop
  integer :: next_index                              ! what the counter that ends the new loop has in the next round
  integer :: known                                   ! values for which the arrays have room
  logical :: are_counted
  integer :: rest, next_rest                         ! the counter of the loop: phi and what follows. 0: it grows, and it is
  integer :: counter, limit                          ! this phi. The loop goes on as long as counter + first_step < limit
  integer(int64) :: first_step
  integer :: together                                ! rounds at once
  integer :: floor_of_lanes                          ! bytes that no lane goes below
  logical :: needs_last                              ! something behind the loop uses values of the last round
  integer, parameter :: most_checks = 6
  integer :: checks, check_store(most_checks), check_other(most_checks)
  logical :: is_strict(most_checks)                  ! the other place can be neither shortly in front nor behind
  integer, parameter :: most_steps = 6
  integer :: steps, step_value(most_steps)           ! what addresses grow by in a round, only known at run time, and the bytes
  integer(int64) :: step_bytes(most_steps)           ! of an element, which it has to be
  integer, parameter :: most_splats = 40
  integer :: splats, splat_of(most_splats), splat_lane(most_splats), splat_value(most_splats)
  integer :: prepare_block                           ! in front of the new loop
  integer :: masks                                   ! 1 while the last rounds are written, which only use some lanes
  integer :: mask_for(8)                             ! by the bytes of a lane, 4 or 8
  integer, parameter :: least_rest = 3, least_work = 8       ! rounds and operations from which on masks are faster
  integer(int64), parameter :: endless = 9223372036854775807_int64

contains

  subroutine make_vectors(is_changed)                ! fronts of loops are known
    logical, intent(out) :: is_changed
    integer :: i, h, count
    logical :: fits
    is_changed = .false.
    if (wide_name == 0) return
    are_counted = .false.
    count = reached_count
    do i = 1, count
      h = sequence(i)
      if (loop_head(h) /= h .or. end_kind(h) /= e_branch) cycle
      if (to_1(h) /= h .and. to_2(h) /= h) cycle
      if (front_of(h) == 0) cycle
      call find_counter(h, fits)
      if (.not. fits) cycle
      if (.not. are_counted) call count_uses()
      call find_roles(h, fits)
      if (fits .and. rest == 0) fits = role_of(limit, h) == r_fixed
      if (fits) call choose_lanes(h, fits)
      if (fits) call find_dependences(h, fits)
      if (.not. fits) cycle
      call build(h)
      is_changed = .true.
    end do
  end subroutine make_vectors

  ! ------ Which loops

  ! Either rest = rest - 1, once more if it is still greater than 0. Or a counter that grows by 1 up to a limit: then rest is 0
  subroutine find_counter(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: c, v, k, stay
    fits = .false.
    rest = 0
    next_rest = 0
    c = end_value(h)
    if (code_of(c) < o_not_equal .or. code_of(c) > o_greater_equal .or. block_of(c) /= h) return
    if (a_of(c) /= t_i32 .and. a_of(c) /= t_i64) return
    stay = code_of(c)
    if (to_1(h) /= h) stay = opposite(stay)
    v = x_of(c)
    k = v
    first_step = 0
    if (code_of(v) == o_add) then
      if (.not. is_constant(y_of(v))) return
      first_step = n_of(y_of(v))
      k = x_of(v)
    end if
    if (code_of(k) /= c_phi .or. block_of(k) /= h) return
    if (y_of(k) /= 2) return
    if (stay == o_greater .and. is_constant(y_of(c)) .and. first_step == -1) then
      if (n_of(y_of(c)) /= 0 .or. from_round(k, h) /= v) return
      rest = k
      next_rest = v
    else if (stay == o_less .or. stay == o_less_equal .or. stay == o_not_equal) then
      limit = y_of(c)
      if (abs(first_step) > 1000) return
      v = from_round(k, h)
      if (code_of(v) /= o_add) return
      if (x_of(v) /= k .or. .not. is_constant(y_of(v))) return
      if (n_of(y_of(v)) /= 1) return
      if (stay == o_less_equal) first_step = first_step - 1
      counter = k
    else
      return
    end if
    fits = .true.
  end subroutine find_counter

  function opposite(code) result(other)
    integer, intent(in) :: code
    integer :: other
    other = o_equal
    if (code == o_equal) other = o_not_equal
    if (code == o_less) other = o_greater_equal
    if (code == o_less_equal) other = o_greater
    if (code == o_greater) other = o_less_equal
    if (code == o_greater_equal) other = o_less
  end function opposite

  function from_round(v, h) result(x)                ! what the phi v gets from the round before
    integer, intent(in) :: v, h
    integer :: x, k
    k = x_of(v)
    if (operand_from(k) /= h) k = k + 1
    x = operand(k)
  end function from_round

  function from_front(v, h) result(x)
    integer, intent(in) :: v, h
    integer :: x, k
    k = x_of(v)
    if (operand_from(k) == h) k = k + 1
    x = operand(k)
  end function from_front

  subroutine count_uses()
    integer :: i, v
    are_counted = .true.
    known = values_count
    call grow(role, known + 1)
    call grow(need, known + 1)
    call grow(lane, known + 1)
    call grow_long(stride, known + 1)
    call grow(twin, known + 1)
    call grow(wide, known + 1)
    call grow(uses, known + 1)
    call grow(last_value, known + 1)
    call grow(kept, known + 1)
    call grow(inner, known + 1)
    do i = 1, known
      uses(i) = 0
      inner(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call count_of(v, uses)
        v = next_of(v)
      end do
      v = end_value(sequence(i))
      if (v > 0) uses(v) = uses(v) + 1
    end do
  end subroutine count_uses

  subroutine count_of(v, counts)                     ! the operands of v
    integer, intent(in) :: v
    integer, intent(inout) :: counts(:)
    integer :: k, x
    if (has_list(code_of(v))) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        x = operand(k)
        if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
      end do
    else
      x = x_of(v)
      if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
      x = y_of(v)
      if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
    end if
    x = z_of(v)
    if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
  end subroutine count_of

  function role_of(v, h) result(r)
    integer, intent(in) :: v, h
    integer :: r
    r = r_fixed
    if (block_of(v) /= h) return
    if (code_of(v) == o_constant .or. (code_of(v) >= o_address .and. code_of(v) <= o_parameter)) return
    r = role(v)
  end function role_of

  subroutine find_roles(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: v, results
    fits = .false.
    v = first_of(h)
    do while (v > 0)
      if (v > known) return
      inner(v) = 0
      need(v) = 0
      lane(v) = 0
      role(v) = r_other
      twin(v) = 0
      wide(v) = 0
      kept(v) = 0
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      call count_of(v, inner)
      v = next_of(v)
    end do
    v = end_value(h)
    if (v > known .or. block_of(v) /= h) return
    inner(v) = inner(v) + 1
    if (inner(v) /= 1) return
    if (rest > 0) then
      if (inner(rest) /= 1 .or. inner(next_rest) /= 2) return
    end if
    steps = 0
    results = 0
    needs_last = .false.
    v = first_of(h)
    do while (v > 0)
      if (uses(v) /= inner(v)) needs_last = .true.
      if (v == rest .or. v == next_rest .or. v == end_value(h)) then
        role(v) = r_control
      else if (code_of(v) == c_phi) then
        call find_role_of_phi(v, h)
      else if (role_of(v, h) /= r_fixed) then
        if (role(v) == r_other) call find_role_of(v, h)
      end if
      if (role_of(v, h) == r_other) return
      if (code_of(v) == o_store .or. role(v) == r_sum) results = results + 1
      v = next_of(v)
    end do
    fits = results > 0
  end subroutine find_roles

  function bytes_at(v, h) result(bytes)              ! that a load or store finds at this address + something, 0: none
    integer, intent(in) :: v, h
    integer(int64) :: bytes
    integer :: w, x
    bytes = 0
    w = first_of(h)
    do while (w > 0)
      if (code_of(w) == o_load .or. code_of(w) == o_store) then
        x = x_of(w)
        if (code_of(x) == o_add .and. x /= v) then
          if (y_of(x) == v) x = v
          if (x /= v) x = x_of(x)
        end if
        if (x == v) bytes = type_bytes(type_of(w))
        if (x == v) return
      end if
      w = next_of(w)
    end do
  end function bytes_at

  subroutine find_role_of_phi(v, h)                  ! a counter, or a sum over the rounds
    integer, intent(in) :: v, h
    integer :: next, other
    if (y_of(v) /= 2) return
    if (type_bytes(type_of(v)) < 4) return
    next = from_round(v, h)
    if (next == 0) return
    if (block_of(next) /= h) return
    if (type_is_real(type_of(v))) then               ! only if the language leaves the order of the additions open
      if (code_of(next) /= o_add .or. n_of(next) /= 1 .or. .not. has_free_sums) return
    end if
    if (code_of(next) == o_add .and. x_of(next) == v .and. .not. type_is_real(type_of(v))) then
      if (is_constant(y_of(next))) then
        role(v) = r_linear
        stride(v) = n_of(y_of(next))
        return
      end if
      if (type_bytes(type_of(v)) == 8) then
        stride(v) = bytes_at(v, h)
        if (stride(v) > 0) then
          if (block_of(y_of(next)) == h .or. steps == most_steps) return
          role(v) = r_linear
          steps = steps + 1
          step_value(steps) = y_of(next)
          step_bytes(steps) = stride(v)
          role(next) = r_linear
          stride(next) = stride(v)
          return
        end if
      end if
    end if
    if (code_of(next) /= o_add .and. code_of(next) /= o_and .and. code_of(next) /= o_or .and. code_of(next) /= o_xor) return
    if (x_of(next) /= v .and. y_of(next) /= v) return
    other = x_of(next)
    if (other == v) other = y_of(next)
    if (other == v .or. uses(v) /= 1 .or. inner(next) /= 1) return
    role(v) = r_sum
    role(next) = r_sum                               ! its other operand is judged when the lanes are found
  end subroutine find_role_of_phi

  subroutine find_role_of(v, h)
    integer, intent(in) :: v, h
    integer :: code, x, y
    code = code_of(v)
    if (code == o_load .or. code == o_store) then
      x = role_of((x_of(v)), h)
      if (x == r_fixed .and. code == o_load) role(v) = r_fixed          ! no store of the loop may meet it, see ask_memory
      if (x /= r_linear) return
      if (stride(x_of(v)) /= type_bytes(type_of(v))) return
      if (code == o_store) then
        y = as_vector(role_of((y_of(v)), h))
        if (y /= r_vector .and. y /= r_fixed) return
      end if
      role(v) = r_vector
      return
    end if
    if (code == o_call) then
      call find_role_of_call(v, h)
      return
    end if
    if (has_list(code) .or. x_of(v) == 0 .or. type_of(v) == t_none) return
    x = role_of((x_of(v)), h)
    y = r_fixed
    if (y_of(v) > 0) y = role_of((y_of(v)), h)
    if ((x == r_linear .or. y == r_linear) .and. (x == r_linear .or. x == r_fixed) .and. (y == r_linear .or. y == r_fixed)) then
      call find_stride(v, x, y)
      if (role(v) /= r_other) return
    end if
    x = as_vector(x)
    y = as_vector(y)
    if (x /= r_vector .and. x /= r_fixed .and. x /= r_mask .or. y /= r_vector .and. y /= r_fixed .and. y /= r_mask) return
    if (code >= o_equal .and. code <= o_greater_equal) then
      if (x == r_mask .or. y == r_mask .or. x == r_fixed .and. y == r_fixed) return
      role(v) = r_mask
    else if (code == c_select) then
      if (x == r_mask .or. y == r_mask .or. role_of((z_of(v)), h) /= r_mask) return
      role(v) = r_vector
    else if (x == r_mask .or. y == r_mask) then
      if (code /= o_and .and. code /= o_or .and. code /= o_xor) return
      if (x /= r_mask) return
      if (y /= r_mask) then                          ! .not. of a comparison
        if (code /= o_xor .or. .not. is_constant(y_of(v))) return
        if (n_of(y_of(v)) /= 1) return
      end if
      role(v) = r_mask
    else if (x == r_fixed .and. y == r_fixed) then
      if (is_known_operation(v)) role(v) = r_fixed
    else if (is_known_operation(v)) then
      role(v) = r_vector
    end if
  end subroutine find_role_of

  subroutine call_in_registers(is_changed)           ! functions with a form for one number get it there and not on the stack
    logical, intent(out) :: is_changed
    integer :: v, x, y
    call join_pairs(is_changed)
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

  ! Two functions of the same number that one call gives, such as sin and cos. The call stands where the first of them stood
  subroutine join_pairs(is_changed)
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
        same_as(v) = both
        same_as(w) = second
        call unlink(first)
        call unlink(other)
        is_changed = .true.
      end do
    end do
  end subroutine join_pairs

  function is_known_at(a, b) result(answer)          ! value a at the place of value b
    integer, intent(in) :: a, b
    logical :: answer
    answer = stands_before(a, b)
    if (block_of(a) /= block_of(b)) answer = dominates((block_of(a)), (block_of(b)))
  end function is_known_at

  subroutine find_role_of_call(v, h)                 ! there has to be a function for a whole register
    integer, intent(in) :: v, h
    integer :: k, r, vectors
    if (n_of(v) /= m_pure .or. .not. type_is_real(type_of(v))) return
    if (wide_form((a_of(v)), widest/type_bytes(type_of(v))) == 0 .or. y_of(v) > 2) return
    vectors = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (type_of(operand(k)) /= type_of(v)) return
      r = as_vector(role_of((operand(k)), h))
      if (r /= r_vector .and. r /= r_fixed) return
      if (r == r_vector) vectors = vectors + 1
    end do
    if (vectors > 0) role(v) = r_vector
  end subroutine find_role_of_call

  function as_vector(role) result(r)                 ! a linear value is also there in all lanes if an operation needs it so
    integer, intent(in) :: role
    integer :: r
    r = role
    if (role == r_linear) r = r_vector
  end function as_vector

  function minus_zero(type) result(bits)
    integer, intent(in) :: type
    integer(int64) :: bits
    bits = ishft(-1_int64, 63)
    if (type == t_f32) bits = 2147483648_int64
  end function minus_zero

  function is_known_operation(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: code
    code = code_of(v)
    if (type_is_real(type_of(v))) then
      answer = code == o_add .or. code == o_subtract .or. code == o_multiply .or. code == o_divide .or. code == o_square_root .or. &
               code == o_convert .or. code == o_negate
    else
      answer = code == o_add .or. code == o_subtract .or. code == o_multiply .or. code == o_and .or. code == o_or .or. &
               code == o_xor .or. code == o_convert .or. code == o_negate
      if (code == o_shift_left .or. code == o_shift_right) then
        if (.not. is_constant(y_of(v))) return
        answer = n_of(y_of(v)) > 0 .and. n_of(y_of(v)) < 8*type_bytes(type_of(v))
      end if
    end if
  end function is_known_operation

  subroutine find_stride(v, x, y)                    ! x and y: roles of the operands
    integer, intent(in) :: v, x, y
    integer(int64) :: first, second
    if (type_is_real(type_of(v)) .or. type_bytes(type_of(v)) < 4) return
    first = 0
    second = 0
    if (x == r_linear) first = stride(x_of(v))
    if (y == r_linear) second = stride(y_of(v))
    select case (code_of(v))
    case (o_add)
      stride(v) = first + second
    case (o_subtract)
      stride(v) = first - second
    case (o_multiply)
      if (.not. is_constant(y_of(v))) return
      if (abs(n_of(y_of(v))) > 1073741824_int64 .or. abs(first) > 1073741824_int64) return
      stride(v) = first*n_of(y_of(v))
    case (o_convert)
      if (type_is_real(a_of(v)) .or. type_bytes(a_of(v)) < 4) return
      if (type_bytes(type_of(v)) < type_bytes(a_of(v))) return
      stride(v) = first
    case default
      return
    end select
    role(v) = r_linear
  end subroutine find_stride

  ! ------ Which range a whole number has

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

  ! ------ How many bytes each number needs

  function bytes_for(bits) result(bytes)
    integer, intent(in) :: bits
    integer :: bytes
    bytes = 1
    if (bits > 8) bytes = 2
    if (bits > 16) bytes = 4
    if (bits > 32) bytes = 8
  end function bytes_for

  subroutine ask(x, bits, h)                         ! the lowest bits of a whole number, the others in its lanes can be anything
    integer, intent(in) :: x, bits, h
    integer :: enough
    if (role_of(x, h) == r_fixed) return
    call find_bits(x, (type_of(x)), .false., enough)
    if (bits < enough) need(x) = max(need(x), bits)
    if (bits >= enough) call ask_whole(x, enough, h)
  end subroutine ask

  subroutine ask_whole(x, bits, h)                   ! these bits show the number, and its lanes have to show it too
    integer, intent(in) :: x, bits, h
    if (role_of(x, h) == r_fixed) return
    need(x) = max(need(x), 8*max(bytes_for(bits), least_lane(x)))
  end subroutine ask_whole

  function least_lane(v) result(bytes)               ! narrower ones than the loop needs anyway only cost conversions
    integer, intent(in) :: v
    integer :: bytes
    bytes = min(floor_of_lanes, type_bytes(type_of(v)))
    if (code_of(v) == o_multiply .or. code_of(v) == o_shift_left .or. code_of(v) == o_shift_right) bytes = max(bytes, 2)
  end function least_lane

  function lane_for(v, bits) result(bytes)
    integer, intent(in) :: v, bits
    integer :: bytes
    bytes = max(bytes_for(bits), least_lane(v))
  end function lane_for

  ! First the narrowest lanes, then all as wide as the widest of these, if the loop then still does as many rounds at once
  subroutine choose_lanes(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: rounds, round, v
    floor_of_lanes = 1
    call find_lanes(h, fits)
    if (.not. fits) return
    rounds = together
    do round = 1, 2
      floor_of_lanes = widest/rounds
      if (round == 2) floor_of_lanes = 1
      v = first_of(h)
      do while (v > 0)
        need(v) = 0
        lane(v) = 0
        v = next_of(v)
      end do
      call find_lanes(h, fits)
      if (fits .and. together == rounds) return
    end do
  end subroutine choose_lanes

  subroutine find_lanes(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: v, most
    fits = .true.
    v = last_of(h)
    do while (v > 0 .and. fits)                      ! what uses a value stands behind it
      if (role_of(v, h) == r_vector .or. role(v) == r_mask) then
        call find_lane(v, h, fits)
      else if (role(v) == r_sum .and. code_of(v) /= c_phi) then
        lane(v) = type_bytes(type_of(v))
        call find_lane_of_sum(v, h, fits)
      else if (role(v) == r_sum) then
        lane(v) = type_bytes(type_of(v))
      else if (role_of(v, h) == r_linear .and. need(v) > 0) then
        lane(v) = lane_for(v, (need(v)))
        if (lane(v) > type_bytes(type_of(v))) fits = .false.
      end if
      v = before_of(v)
    end do
    if (.not. fits) return
    most = 1
    v = first_of(h)
    do while (v > 0)
      most = max(most, lane(v))
      v = next_of(v)
    end do
    together = widest/most
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_call .and. lane(v)*together /= widest) fits = .false.
      if (role_of(v, h) == r_linear .and. lane(v) > 0) then    ! the distances of the lanes have to fit into one byte each
        if (together > 8 .or. lane(v) < 4 .or. abs(stride(v)) > 15) fits = .false.
      end if
      v = next_of(v)
    end do
  end subroutine find_lanes

  subroutine find_lane_of_sum(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: x
    x = x_of(v)
    if (role_of(x, h) == r_sum) x = y_of(v)
    if (as_vector(role_of(x, h)) /= r_vector) fits = .false.
    if (fits .and. .not. type_is_real(type_of(v))) call ask(x, 8*type_bytes(type_of(v)), h)
  end subroutine find_lane_of_sum

  subroutine find_lane(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: code, x, y, bits, n, k, type
    logical :: is_real
    code = code_of(v)
    type = type_of(v)
    x = x_of(v)
    y = y_of(v)
    n = need(v)
    is_real = type_is_real(type)
    if (code == o_load) then
      lane(v) = type_bytes(type)
      return
    else if (code == o_store) then
      lane(v) = type_bytes(type)
      if (.not. is_real) call ask(y, 8*type_bytes(type), h)
      return
    else if (role(v) == r_mask) then
      call find_lane_of_mask(v, h, fits)
      return
    else if (code == c_select) then
      lane(v) = lane_for(v, n)
      if (is_real) lane(v) = type_bytes(type)
      if (.not. is_real) call ask(x, n, h)
      if (.not. is_real) call ask(y, n, h)
      need(z_of(v)) = max(need(z_of(v)), lane(v))
      return
    else if (code == o_convert) then
      call find_lane_of_convert(v, h, fits)
      return
    else if (is_real) then
      lane(v) = type_bytes(type)
      return
    end if
    select case (code)
    case (o_shift_right)
      k = int(n_of(y))
      call find_bits(x, type, .false., bits)
      bits = min(bits, n + k)
      lane(v) = lane_for(v, bits)
      call ask(x, bits, h)
      if (lane(v) == 8 .and. .not. is_never_negative(x, type)) fits = .false.
    case (o_shift_left, o_negate)
      lane(v) = lane_for(v, n)
      call ask(x, n, h)
    case (o_and)
      lane(v) = lane_for(v, n)
      bits = n
      if (is_constant(y)) then
        if (n_of(y) >= 0) then
          do while (bits > 1)
            if (ishft(n_of(y), 1 - bits) /= 0) exit
            bits = bits - 1
          end do
        end if
      end if
      call ask(x, bits, h)
      call ask(y, n, h)
    case default
      lane(v) = lane_for(v, n)
      if (code == o_multiply .and. lane(v) == 8) then
        if (.not. has_32_bits(y)) fits = .false.
      end if
      call ask(x, n, h)
      call ask(y, n, h)
    end select
    if (lane(v) > type_bytes(type)) fits = .false.
  end subroutine find_lane

  subroutine find_lane_of_mask(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: x, y, first, second
    integer(int64) :: low, high
    x = x_of(v)
    y = y_of(v)
    if (code_of(v) < o_equal .or. code_of(v) > o_greater_equal) then
      lane(v) = need(v)
      need(x) = max(need(x), need(v))
      if (role_of(y, h) == r_mask) need(y) = max(need(y), need(v))
      if (need(v) == 0) fits = .false.
      return
    end if
    if (type_is_real(a_of(v))) then
      lane(v) = type_bytes(a_of(v))
      return
    end if
    if (a_of(v) == t_u64) then                       ! the instructions compare with a sign
      call find_range_as(x, t_u64, 8, low, high)
      if (high == endless) fits = .false.
      call find_range_as(y, t_u64, 8, low, high)
      if (high == endless) fits = .false.
    end if
    call find_bits(x, (a_of(v)), .true., first)
    call find_bits(y, (a_of(v)), .true., second)
    lane(v) = max(bytes_for(max(first, second)), min(floor_of_lanes, type_bytes(a_of(v))))
    call ask_whole(x, first, h)
    call ask_whole(y, second, h)
  end subroutine find_lane_of_mask

  subroutine find_lane_of_convert(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: from, to, bits, x
    x = x_of(v)
    from = a_of(v)
    to = type_of(v)
    if (as_vector(role_of(x, h)) /= r_vector) fits = .false.
    if (.not. fits) return
    if (type_is_real(from) .and. type_is_real(to)) then
      lane(v) = type_bytes(to)
    else if (type_is_real(from)) then
      lane(v) = 4
      if (need(v) > 32 .or. type_bytes(to) < 4) fits = .false.
    else if (type_is_real(to)) then
      lane(v) = type_bytes(to)
      call find_bits(x, from, .true., bits)
      if (bits > 32) fits = .false.
      call ask_whole(x, bits, h)
    else
      lane(v) = lane_for(v, need(v))
      call ask(x, min(need(v), 8*type_bytes(from)), h)
    end if
  end subroutine find_lane_of_convert

  ! ------ Which memory the rounds share

  subroutine find_dependences(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: v, w
    fits = .true.
    checks = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_store) then
        w = first_of(h)
        do while (w > 0)
          if (code_of(w) == o_load) then
            call compare_places(v, w, h, fits)
          else if (code_of(w) == o_store .and. w /= v) then
            if (stands_before(v, w)) call compare_places(v, w, h, fits)
          end if
          if (.not. fits) return
          w = next_of(w)
        end do
      end if
      v = next_of(v)
    end do
  end subroutine find_dependences

  subroutine compare_places(s, m, h, fits)           ! store s and another load or store
    integer, intent(in) :: s, m, h
    logical, intent(inout) :: fits
    integer(int64) :: distance
    integer :: x, y
    if (are_distinct((fact_of(s)), (fact_of(m)), h)) return
    if (x_of(s) == x_of(m)) then
      distance = n_of(m) - n_of(s)
      if (abs(distance) >= widest) return
      if (code_of(m) == o_load .and. type_bytes(type_of(m)) == type_bytes(type_of(s))) then
        if (distance == 0) return                    ! each lane gets what its own round has stored
        if (distance > 0 .and. stands_before(m, s)) return
      end if
      fits = .false.
      return
    end if
    x = start_of(x_of(s), h)
    y = start_of(x_of(m), h)
    if (is_named(x) .and. is_named(y)) then
      if (code_of(x) /= code_of(y) .or. a_of(x) /= a_of(y)) return
    end if
    if (is_asked(s, m)) return
    if (checks == most_checks) then
      fits = .false.
      return
    end if
    checks = checks + 1
    check_store(checks) = s
    check_other(checks) = m
    is_strict(checks) = .false.
  end subroutine compare_places

  ! A load and a store of the same place need only one question, then for both orders
  function is_asked(s, m) result(answer)
    integer, intent(in) :: s, m
    logical :: answer
    integer :: k
    answer = .true.
    do k = 1, checks
      is_strict(k) = .true.
      if (are_same_places(s, (check_store(k))) .and. are_same_places(m, (check_other(k)))) return
      if (are_same_places(m, (check_store(k))) .and. are_same_places(s, (check_other(k)))) return
    end do
    answer = .false.
  end function is_asked

  function are_same_places(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = x_of(a) == x_of(b) .and. n_of(a) == n_of(b) .and. type_bytes(type_of(a)) == type_bytes(type_of(b))
  end function are_same_places

  function start_of(v, h) result(x)                  ! behind sums and counters: the address in front of the loop
    integer, intent(in) :: v, h
    integer :: x, steps
    x = v
    do steps = 1, 20
      if (code_of(x) == c_phi .and. block_of(x) == h) then
        x = from_front(x, h)
      else if (code_of(x) == o_add) then
        x = x_of(x)
      else
        return
      end if
    end do
  end function start_of

  function stands_before(a, b) result(answer)        ! in the same block
    integer, intent(in) :: a, b
    logical :: answer
    integer :: v
    answer = .true.
    v = next_of(a)
    do while (v > 0)
      if (v == b) return
      v = next_of(v)
    end do
    answer = .false.
  end function stands_before

  ! ------ The new loop
  !
  !   front:   enough rounds?                      otherwise h
  !   ask:     does the processor have the instructions, and does no store meet other memory?      otherwise h
  !   prepare: the same number in all lanes
  !   loop
  !   behind:  sums, are there rounds left?        otherwise the exit of h
  !
  ! If nothing behind the loop needs values from it and it calculates enough, the rest is one more round with a mask, and h is only
  ! for processors without AVX2 and for memory that overlaps:
  !
  !   front:   at least least_rest rounds?         otherwise h
  !   prepare: enough for the loop?                otherwise some
  !   behind:  are there rounds left?              otherwise done
  !   some:    the last rounds
  !   done:    the exit of h

  subroutine build(h)
    integer, intent(in) :: h
    integer :: front, question, prepare, loop, behind, exit_block, v, count, least, k, new_rest, now_rest, type, left, index
    logical :: has_mask
    wide_used = .true.
    front = front_of(h)
    exit_block = to_1(h)
    if (exit_block == h) exit_block = to_2(h)
    has_mask = takes_mask(h)
    call new_blocks(h, 4, question)
    prepare = question + 1
    loop = question + 2
    behind = question + 3
    prepare_block = prepare
    splats = 0
    call find_count(front, h, count)
    type = type_of(count)
    least = together
    if (needs_last) least = together + 1
    if (has_mask) least = least_rest
    end_kind(front) = e_branch
    end_value(front) = compared(front, o_greater_equal, type, count, whole(front, type, int(least, int64)))
    to_1(front) = question
    to_2(front) = h
    call add_from(h, front, question)
    call ask_memory(question, h, count)
    if (has_mask) least = together
    to_1(question) = prepare
    to_2(question) = h
    end_kind(prepare) = e_jump
    to_1(prepare) = loop
    call find_ends(h, prepare, count, left, index)
    call open_phis(h, prepare, loop)
    call open_ramps(h, prepare, loop)
    if (rest > 0) then
      now_rest = twin(rest)
    else
      now_rest = new_phi(loop, prepare, type, count)
    end if
    masks = 0
    call write_round(loop, h)
    new_rest = made(loop, o_add, type, now_rest, whole(loop, type, int(-together, int64)))
    call close_phis(h, loop, new_rest, index)
    call close_ramps(h, loop)
    if (rest == 0) call close_phi(now_rest, loop, new_rest)
    end_kind(loop) = e_branch
    if (index > 0) then
      end_value(loop) = compared(loop, o_not_equal, (type_of(index)), next_index, (last_value(index)))
    else
      end_value(loop) = compared(loop, o_greater_equal, type, new_rest, whole(loop, type, int(least, int64)))
    end if
    to_1(loop) = loop
    to_2(loop) = behind
    if (has_mask) then
      call write_rest(h, prepare, behind, exit_block, count, left)
      return
    end if
    call leave_phis(h, front, behind, left)
    v = made(behind, c_quiet, t_i32, 0, 0)
    end_kind(behind) = e_jump
    to_1(behind) = h
    if (needs_last) return
    end_kind(behind) = e_branch
    end_value(behind) = compared(behind, o_equal, type, left, whole(behind, type, 0_int64))
    to_1(behind) = exit_block
    to_2(behind) = h
    k = 0
    v = first_of(exit_block)
    if (v > 0) then
      if (code_of(v) == c_phi) k = 1
    end if
    if (k == 1) call add_from(exit_block, h, behind)
  end subroutine build

  ! What is known in front of the loop: the rounds that it leaves over, last_value of each linear phi, and index: the one
  ! whose last value ends the loop, so that no other counter is needed. 0: none
  subroutine find_ends(h, b, count, left, index)
    integer, intent(in) :: h, b, count
    integer, intent(out) :: left, index
    integer :: v, done, type, rounds
    type = type_of(count)
    left = count
    if (needs_last) left = made(b, o_add, type, count, whole(b, type, -1_int64))
    left = made(b, o_and, type, left, whole(b, type, int(together - 1, int64)))
    if (needs_last) left = made(b, o_add, type, left, whole(b, type, 1_int64))
    done = made(b, o_subtract, type, count, left)
    index = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (v /= rest .and. role(v) /= r_sum) then
        rounds = done
        if (type_bytes(type_of(v)) == 8 .and. type_bytes(type) == 4) rounds = long(b, done)
        if (type_bytes(type_of(v)) == 4 .and. type_bytes(type) == 8) then
          rounds = made(b, o_convert, t_i32, done, 0)
          a_of(rounds) = type
        end if
        rounds = made(b, o_multiply, type_of(v), rounds, whole(b, type_of(v), (stride(v))))
        last_value(v) = made(b, o_add, type_of(v), rounds, from_front(v, h))
        if (stride(v) > 0 .and. type_bytes(type_of(v)) == 8 .and. uses(v) > 1) then
          if (index == 0) then
            index = v
          else if (uses(v) > uses(index)) then
            index = v
          end if
        end if
      end if
      v = next_of(v)
    end do
  end subroutine find_ends

  subroutine write_round(b, h)                       ! of all lanes
    integer, intent(in) :: b, h
    integer :: v, w, x
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) then
        select case (role_of(v, h))
        case (r_linear)
          w = scalar(v, b, h)
        case (r_vector, r_mask)
          call write_vector(v, b, h)
        case (r_sum)
          x = x_of(v)
          if (role_of(x, h) == r_sum) x = y_of(v)
          w = lanes_value(b, code_of(v), lane(v), wide(phi_of_sum(v, h)), in_lanes(x, (type_of(v)), (lane(v)), .false., b, h))
          if (type_is_real(type_of(v))) type_of(w) = type_of(v)
          wide(v) = w
        end select
      end if
      v = next_of(v)
    end do
  end subroutine write_round

  ! Masks exist for numbers of 4 and 8 bytes. A masked store costs up to 12 cycles, so there has to be something to calculate. Real
  ! numbers are left out, because the lanes without a number could set the flags of IEEE arithmetic
  function takes_mask(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: v, work
    answer = .false.
    if (needs_last) return
    work = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_load .or. code_of(v) == o_store) then
        if (type_bytes(type_of(v)) < 4) return
      else if (role(v) == r_vector .or. role(v) == r_mask) then
        if (type_is_real(type_of(v))) return
        if (code_of(v) == o_convert .and. type_is_real(a_of(v))) return
        work = work + 1
      else if (role(v) == r_sum) then
        return
      end if
      v = next_of(v)
    end do
    answer = work >= least_work
  end function takes_mask

  subroutine write_rest(h, prepare, behind, exit_block, count, left)
    integer, intent(in) :: h, prepare, behind, exit_block, count, left
    integer :: some, done, v, w, now, type, k
    type = type_of(count)
    call new_blocks(h, 2, some)
    done = some + 1
    end_kind(prepare) = e_branch
    end_value(prepare) = compared(prepare, o_greater_equal, type, count, whole(prepare, type, int(together, int64)))
    to_2(prepare) = some
    end_kind(behind) = e_branch
    end_value(behind) = compared(behind, o_equal, type, left, whole(behind, type, 0_int64))
    to_1(behind) = done
    to_2(behind) = some
    now = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == c_phi) then
        w = new_phi(some, prepare, (type_of(v)), from_front(v, h))
        if (v == rest) then
          call close_phi(w, behind, left)
          now = w
        else
          call close_phi(w, behind, (last_value(v)))
        end if
        twin(v) = w
      else
        twin(v) = 0
        wide(v) = 0
      end if
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      if (is_ramp(v, h)) wide(v) = ramp(lanes_value(some, c_splat, (lane(v)), scalar(v, some, h), 0), v, some)
      v = next_of(v)
    end do
    if (now == 0) then
      now = new_phi(some, prepare, type, count)
      call close_phi(now, behind, left)
    end if
    call make_masks(some, now)
    call write_round(some, h)
    end_kind(some) = e_jump
    to_1(some) = done
    v = made(done, c_quiet, t_i32, 0, 0)
    end_kind(done) = e_jump
    to_1(done) = exit_block
    k = 0
    v = first_of(exit_block)
    if (v > 0) then
      if (code_of(v) == c_phi) k = 1
    end if
    if (k == 1) call add_from(exit_block, h, done)
  end subroutine write_rest

  subroutine make_masks(b, count)                    ! as many bytes with all bits, each made as wide as a lane
    integer, intent(in) :: b, count
    integer :: n, bits, m, bytes
    n = count
    if (type_of(count) /= t_i64) n = long(b, count)
    n = made(b, o_multiply, t_i64, n, whole(b, t_i64, 8_int64))
    n = made(b, o_subtract, t_i64, whole(b, t_i64, 64_int64), n)
    n = made(b, o_shift_right, t_u64, whole(b, t_u64, -1_int64), n)
    bits = lanes_value(b, c_bits, 1, n, 0)
    masks = 1
    do bytes = 4, widest/together, 4
      m = lanes_value(b, o_convert, bytes, bits, 0)
      a_of(m) = t_i8
      mask_for(bytes) = m
    end do
  end subroutine make_masks

  subroutine find_count(front, h, count)             ! of the rounds, at least 1 or meaningless and not greater than 0
    integer, intent(in) :: front, h
    integer, intent(out) :: count
    integer :: type, x, y
    if (rest > 0) then
      count = from_front(rest, h)
      return
    end if
    type = type_of(counter)
    x = first_value(limit, front, h)
    y = from_front(counter, h)
    if (type_bytes(type) == 4) then
      x = long(front, x)
      y = long(front, y)
    end if
    count = made(front, o_subtract, t_i64, x, y)
    if (first_step /= 1) count = made(front, o_add, t_i64, count, whole(front, t_i64, 1 - first_step))
  end subroutine find_count

  function long(b, v) result(w)
    integer, intent(in) :: b, v
    integer :: w
    w = made(b, o_convert, t_i64, v, 0)
    a_of(w) = t_i32
  end function long

  subroutine new_blocks(h, count, first)             ! they stand in front of h, numbers from first on
    integer, intent(in) :: h, count
    integer, intent(out) :: first
    integer :: i, place, b
    first = new_block()
    do i = 2, count
      b = new_block()
    end do
    place = 0
    do i = 1, order_count
      if (order(i) == h) place = i
    end do
    order_count = order_count + count
    call grow(order, order_count)
    do i = order_count, place + count, -1
      order(i) = order(i - count)
    end do
    do i = 1, count
      order(place + i - 1) = first + i - 1
    end do
  end subroutine new_blocks

  function made(b, code, type, x, y) result(v)       ! a new value at the end of block b
    integer, intent(in) :: b, code, type, x, y
    integer :: v
    v = make_value(code, type, x, y, 0_int64)
    call link_last(b, v)
  end function made

  function whole(b, type, n) result(v)
    integer, intent(in) :: b, type
    integer(int64), intent(in) :: n
    integer :: v
    v = make_value(o_constant, type, 0, 0, n)
    call link_last(b, v)
  end function whole

  function compared(b, code, type, x, y) result(v)
    integer, intent(in) :: b, code, type, x, y
    integer :: v
    v = made(b, code, t_i32, x, y)
    a_of(v) = type
  end function compared

  function lanes_value(b, code, bytes, x, y) result(v)
    integer, intent(in) :: b, code, bytes, x, y
    integer :: v
    v = made(b, code, type_of_lane(bytes, .true.), x, y)
    lanes_of(v) = together
  end function lanes_value

  function type_of_lane(bytes, is_signed) result(type)
    integer, intent(in) :: bytes
    logical, intent(in) :: is_signed
    integer :: type
    type = t_i8
    if (bytes == 2) type = t_i16
    if (bytes == 4) type = t_i32
    if (bytes == 8) type = t_i64
    if (.not. is_signed) type = type + t_u8 - t_i8
  end function type_of_lane

  ! The questions that only the program itself can answer. Places in the first round: a store may not come within the vector behind
  ! the start of what is read before it
  subroutine ask_memory(question, h, count)
    integer, intent(in) :: question, h, count
    integer :: i, s, m, a, b, c, d, answer, rounds
    if (has_avx2) then
      answer = whole(question, t_i32, 1_int64)
    else
      c = made(question, c_wide, t_i32, 0, 0)
      a_of(c) = wide_name
      answer = compared(question, o_equal, t_i32, c, whole(question, t_i32, 2_int64))
    end if
    do i = 1, steps
      c = compared(question, o_equal, t_i64, step_value(i), whole(question, t_i64, step_bytes(i)))
      answer = made(question, o_and, t_i32, answer, c)
    end do
    rounds = 0
    do i = 1, checks
      s = check_store(i)
      m = check_other(i)
      a = first_place(s, question, h)
      b = first_place(m, question, h)
      if (type_bytes(type_of(s)) == type_bytes(type_of(m)) .and. role_of((x_of(m)), h) /= r_fixed) then
        d = made(question, o_subtract, t_u64, a, b)
        if (code_of(m) == o_load .and. .not. is_strict(i) .and. stands_before(m, s)) then
          d = made(question, o_add, t_u64, d, whole(question, t_u64, -1_int64))
          c = compared(question, o_greater_equal, t_u64, d, whole(question, t_u64, int(widest - 1, int64)))
        else
          d = made(question, o_add, t_u64, d, whole(question, t_u64, int(widest - 1, int64)))
          c = compared(question, o_greater_equal, t_u64, d, whole(question, t_u64, int(2*widest - 1, int64)))
        end if
      else                                           ! one lies completely in front of the other
        if (rounds == 0) then
          rounds = count
          if (type_of(count) /= t_i64) rounds = long(question, count)
        end if
        d = made(question, o_multiply, t_i64, rounds, whole(question, t_i64, int(type_bytes(type_of(s)), int64)))
        d = made(question, o_add, t_u64, a, d)
        c = compared(question, o_less_equal, t_u64, d, b)
        d = whole(question, t_i64, int(type_bytes(type_of(m)), int64))
        if (role_of((x_of(m)), h) /= r_fixed) d = made(question, o_multiply, t_i64, rounds, d)
        d = made(question, o_add, t_u64, b, d)
        d = compared(question, o_less_equal, t_u64, d, a)
        c = made(question, o_or, t_i32, c, d)
      end if
      answer = made(question, o_and, t_i32, answer, c)
    end do
    end_kind(question) = e_branch
    end_value(question) = answer
  end subroutine ask_memory

  function first_place(v, b, h) result(w)            ! the address of load or store v in the first round
    integer, intent(in) :: v, b, h
    integer :: w
    w = first_value((x_of(v)), b, h)
    if (n_of(v) /= 0) w = made(b, o_add, t_u64, w, whole(b, t_u64, (n_of(v))))
  end function first_place

  recursive function first_value(v, b, h) result(w)  ! of a linear or fixed value
    integer, intent(in) :: v, b, h
    integer :: w, x, y
    w = v
    if (v == 0) return
    if (block_of(v) /= h) return
    if (code_of(v) == c_phi) then
      w = from_front(v, h)
      return
    end if
    x = first_value((x_of(v)), b, h)
    y = first_value((y_of(v)), b, h)
    w = make_value(code_of(v), type_of(v), x, y, n_of(v))
    a_of(w) = a_of(v)
    fact_of(w) = fact_of(v)
    call link_last(b, w)
  end function first_value

  function kept_value(v, h) result(w)                ! of a fixed value
    integer, intent(in) :: v, h
    integer :: w
    if (kept(v) == 0) kept(v) = first_value(v, prepare_block, h)
    w = kept(v)
  end function kept_value

  function start_of_sum(next) result(n)
    integer, intent(in) :: next
    integer(int64) :: n
    n = 0
    if (code_of(next) == o_and) n = -1
  end function start_of_sum

  function new_phi(loop, prepare, type, start) result(v)       ! close_phi gives it the second operand
    integer, intent(in) :: loop, prepare, type, start
    integer :: v
    v = make_value(c_phi, type, new_operands(2), 1, 0_int64)
    operand(x_of(v)) = start
    operand_from(x_of(v)) = prepare
    call link_last(loop, v)
  end function new_phi

  subroutine open_phis(h, prepare, loop)
    integer, intent(in) :: h, prepare, loop
    integer :: v, w, start
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      start = from_front(v, h)
      if (role(v) == r_sum) then
        w = whole(prepare, type_of(v), start_of_sum(from_round(v, h)))
        start = splat(w, lane(v))
      end if
      w = new_phi(loop, prepare, (type_of(v)), start)
      if (role(v) == r_sum) then
        lanes_of(w) = together
        if (.not. type_is_real(type_of(v))) type_of(w) = type_of_lane(lane(v), .true.)
        wide(v) = w
      else
        twin(v) = w
      end if
      v = next_of(v)
    end do
  end subroutine open_phis

  ! ------ Linear values in lanes: i, i + 1, i + 2, ... They go on by a sum of their own

  function is_ramp(v, h) result(answer)
    integer, intent(in) :: v, h
    logical :: answer
    answer = role_of(v, h) == r_linear .and. lane(v) > 0
  end function is_ramp

  function ramp(first, v, b) result(w)               ! first: the value of the first lane in all lanes
    integer, intent(in) :: first, v, b
    integer :: w, k, bits
    integer(int64) :: packed
    packed = 0
    do k = 0, together - 1                           ! the distances, one byte each
      packed = ior(packed, ishft(iand(k*stride(v), 255_int64), 8*k))
    end do
    bits = lanes_value(b, c_bits, 1, whole(b, t_i64, packed), 0)
    w = lanes_value(b, o_convert, (lane(v)), bits, 0)
    a_of(w) = t_i8
    w = lanes_value(b, o_add, (lane(v)), first, w)
  end function ramp

  subroutine open_ramps(h, prepare, loop)
    integer, intent(in) :: h, prepare, loop
    integer :: v, w
    v = first_of(h)
    do while (v > 0)
      if (is_ramp(v, h)) then
        w = ramp(splat(first_value(v, prepare, h), (lane(v))), v, prepare)
        wide(v) = new_phi(loop, prepare, type_of_lane((lane(v)), .true.), w)
        lanes_of(wide(v)) = together
      end if
      v = next_of(v)
    end do
  end subroutine open_ramps

  subroutine close_ramps(h, loop)
    integer, intent(in) :: h, loop
    integer :: v, step
    v = first_of(h)
    do while (v > 0)
      if (is_ramp(v, h)) then
        step = splat(whole(prepare_block, t_i64, together*stride(v)), (lane(v)))
        call close_phi((wide(v)), loop, lanes_value(loop, o_add, (lane(v)), (wide(v)), step))
      end if
      v = next_of(v)
    end do
  end subroutine close_ramps

  function phi_of_sum(v, h) result(p)
    integer, intent(in) :: v, h
    integer :: p
    p = x_of(v)
    if (role_of(p, h) /= r_sum .or. code_of(p) /= c_phi) p = y_of(v)
  end function phi_of_sum

  subroutine close_phis(h, loop, new_rest, index)    ! what the next round gets
    integer, intent(in) :: h, loop, new_rest, index
    integer :: v, w, next
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (v == rest) then
        w = twin(v)
        next = new_rest
      else if (role(v) == r_sum) then
        w = wide(v)
        next = wide(from_round(v, h))
      else
        w = twin(v)
        next = made(loop, o_add, type_of(v), w, whole(loop, type_of(v), together*stride(v)))
        if (v == index) next_index = next
      end if
      call close_phi(w, loop, next)
      v = next_of(v)
    end do
  end subroutine close_phis

  subroutine close_phi(v, loop, next)
    integer, intent(in) :: v, loop, next
    operand(x_of(v) + 1) = next
    operand_from(x_of(v) + 1) = loop
    y_of(v) = 2
  end subroutine close_phi

  subroutine leave_phis(h, front, behind, left)  ! where the loop h goes on
    integer, intent(in) :: h, front, behind, left
    integer :: v, x, next
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (v == rest) then
        x = left
      else if (role(v) == r_sum) then
        next = from_round(v, h)
        x = made(behind, c_reduce, type_of(v), wide(next), 0)
        n_of(x) = code_of(next)
        x = made(behind, code_of(next), type_of(v), start_from(v, front), x)
      else
        x = last_value(v)
      end if
      call add_operand(v, x, behind)
      v = next_of(v)
    end do
  end subroutine leave_phis

  function start_from(v, front) result(x)
    integer, intent(in) :: v, front
    integer :: x, k
    x = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (operand_from(k) == front) x = operand(k)
    end do
  end function start_from

  recursive function scalar(v, b, h) result(w)       ! the linear or fixed value v in the first of the present rounds
    integer, intent(in) :: v, b, h
    integer :: w, x, y
    w = v
    if (v == 0) return
    if (block_of(v) /= h) return
    w = twin(v)
    if (w > 0) return
    if (role(v) == r_fixed) then
      w = kept_value(v, h)
      return
    end if
    x = scalar((x_of(v)), b, h)
    y = scalar((y_of(v)), b, h)
    w = make_value(code_of(v), type_of(v), x, y, n_of(v))
    a_of(w) = a_of(v)
    call link_last(b, w)
    twin(v) = w
  end function scalar

  function splat(v, bytes) result(w)                 ! made in front of the loop
    integer, intent(in) :: v, bytes
    integer :: w, i
    do i = 1, splats
      if (splat_of(i) == v .and. splat_lane(i) == bytes) then
        w = splat_value(i)
        return
      end if
    end do
    w = lanes_value(prepare_block, c_splat, bytes, v, 0)
    if (splats == most_splats) return
    splats = splats + 1
    splat_of(splats) = v
    splat_lane(splats) = bytes
    splat_value(splats) = w
  end function splat

  function fit_of(x, bits) result(fit)               ! 1: the numbers in the lanes fit into these bits with sign, 2: without
    integer, intent(in) :: x, bits
    integer(int64) :: fit, low, high
    fit = 0
    if (code_of(x) /= o_load .and. need(x) < 8*lane(x)) return       ! the upper bits of the lanes have no meaning
    call find_range(x, 8, low, high)
    if (bits > 32) return
    if (low >= -ishft(1_int64, bits - 1) .and. high < ishft(1_int64, bits - 1)) fit = 1
    if (low >= 0 .and. high < ishft(1_int64, bits)) fit = 2
  end function fit_of

  function in_lanes(x, type, bytes, is_mask, b, h) result(w)   ! operand x, read as this type, with lanes of this size
    integer, intent(in) :: x, type, bytes, b, h
    logical, intent(in) :: is_mask
    integer :: w, now, own, v
    if (role_of(x, h) == r_fixed) then
      v = x
      if (block_of(x) == h) v = kept_value(x, h)
      w = splat(v, bytes)
      return
    end if
    w = wide(x)
    now = lane(x)
    if (now < bytes) then                            ! with its own sign as far as its type goes, then as the operation reads it
      own = min(bytes, max(4, type_bytes(type_of(x))))
      if (is_mask) own = bytes
      if (now < own) then
        v = w
        w = lanes_value(b, o_convert, own, v, 0)
        a_of(w) = type_of_lane(now, is_mask .or. .not. is_never_negative(x, (type_of(x))))
      end if
      if (max(now, own) < bytes) then
        v = w
        w = lanes_value(b, o_convert, bytes, v, 0)
        a_of(w) = type_of_lane(max(now, own), .not. is_never_negative(x, type))
      end if
      return
    end if
    do while (now > bytes)
      now = now/2
      v = w
      w = lanes_value(b, o_convert, now, v, 0)
      a_of(w) = type_of_lane(2*now, .true.)
      n_of(w) = 1
      if (.not. is_mask) n_of(w) = fit_of(x, 8*now)
    end do
  end function in_lanes

  subroutine write_vector(v, b, h)
    integer, intent(in) :: v, b, h
    integer :: code, x, y, w, bytes, type, z
    code = code_of(v)
    type = type_of(v)
    bytes = lane(v)
    if (code == o_load .or. code == o_store) then
      x = scalar((x_of(v)), b, h)
      y = 0
      if (code == o_store) y = in_lanes((y_of(v)), type, bytes, .false., b, h)
      w = make_value(code, type, x, y, n_of(v))
      fact_of(w) = fact_of(v)
      lanes_of(w) = together
      if (masks > 0) z_of(w) = mask_for(type_bytes(type))
      call link_last(b, w)
    else if (code == o_convert) then
      call write_vector_convert(v, b, h, w)
    else if (code == o_call) then                    ! the last operand is the first argument
      x = in_lanes((operand(x_of(v) + y_of(v) - 1)), type, bytes, .false., b, h)
      y = 0
      if (y_of(v) == 2) y = in_lanes((operand(x_of(v))), type, bytes, .false., b, h)
      w = lanes_value(b, c_wide_call, bytes, x, y)
      type_of(w) = type
      a_of(w) = wide_form((a_of(v)), together)
    else if (code >= o_equal .and. code <= o_greater_equal) then
      x = in_lanes((x_of(v)), (a_of(v)), bytes, .false., b, h)
      y = in_lanes((y_of(v)), (a_of(v)), bytes, .false., b, h)
      w = lanes_value(b, code, bytes, x, y)
      a_of(w) = type_of_lane(bytes, .true.)
      if (type_is_real(a_of(v))) a_of(w) = a_of(v)
    else if (role(v) == r_mask) then
      x = in_lanes((x_of(v)), type, bytes, .true., b, h)
      if (role_of((y_of(v)), h) == r_mask) then
        y = in_lanes((y_of(v)), type, bytes, .true., b, h)
      else
        y = splat(whole(prepare_block, t_i32, -1_int64), bytes)
      end if
      w = lanes_value(b, code, bytes, x, y)
    else if (code == c_select) then
      x = in_lanes((x_of(v)), type, bytes, .false., b, h)
      y = in_lanes((y_of(v)), type, bytes, .false., b, h)
      z = in_lanes((z_of(v)), type, bytes, .true., b, h)
      w = lanes_value(b, code, bytes, x, y)
      z_of(w) = z
      if (type_is_real(type)) type_of(w) = type
    else if (code == o_shift_left .or. code == o_shift_right) then
      x = in_lanes((x_of(v)), type, bytes, .false., b, h)
      w = lanes_value(b, code, bytes, x, 0)
      n_of(w) = n_of(y_of(v))
      if (code == o_shift_right .and. is_never_negative((x_of(v)), type)) type_of(w) = type_of_lane(bytes, .false.)
    else if (code == o_negate .and. .not. type_is_real(type)) then
      x = splat(whole(prepare_block, t_i32, 0_int64), bytes)
      y = in_lanes((x_of(v)), type, bytes, .false., b, h)
      w = lanes_value(b, o_subtract, bytes, x, y)
    else if (code == o_negate) then                  ! -0.0 - x is -x for all numbers, also for both zeros
      x = splat(whole(prepare_block, type, minus_zero(type)), bytes)
      y = in_lanes((x_of(v)), type, bytes, .false., b, h)
      w = lanes_value(b, o_subtract, bytes, x, y)
      type_of(w) = type
    else
      x = in_lanes((x_of(v)), type, bytes, .false., b, h)
      y = 0
      if (y_of(v) > 0) y = in_lanes((y_of(v)), type, bytes, .false., b, h)
      w = lanes_value(b, code, bytes, x, y)
      if (type_is_real(type)) type_of(w) = type
      if (code == o_multiply .and. bytes == 8 .and. .not. type_is_real(type)) then      ! n = 2: x also has only 32 bits
        n_of(w) = 1
        if (has_32_bits((x_of(v)))) n_of(w) = 2
      end if
    end if
    wide(v) = w
  end subroutine write_vector

  subroutine write_vector_convert(v, b, h, w)
    integer, intent(in) :: v, b, h
    integer, intent(out) :: w
    integer :: x, from, to
    from = a_of(v)
    to = type_of(v)
    if (type_is_real(to) .and. .not. type_is_real(from)) then
      x = in_lanes((x_of(v)), from, 4, .false., b, h)
      w = lanes_value(b, o_convert, 4, x, 0)
      type_of(w) = to
      a_of(w) = t_i32
    else if (type_is_real(from)) then
      x = in_lanes((x_of(v)), from, type_bytes(from), .false., b, h)
      w = lanes_value(b, o_convert, 4, x, 0)
      if (type_is_real(to)) type_of(w) = to
      a_of(w) = from
    else                                             ! only the bytes change that others look at
      w = in_lanes((x_of(v)), from, (lane(v)), .false., b, h)
    end if
  end subroutine write_vector_convert

end module vectors
