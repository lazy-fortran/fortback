! The new loop with several rounds at once. It stands in front of the old one, which does what is left.
module vector_code
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_i8, t_i16, t_i32, t_i64, t_u8, t_u64, t_f64, o_constant, o_load, o_store, o_add, &
                o_subtract, o_multiply, o_and, o_or, o_shift_left, o_shift_right, o_equal, o_not_equal, o_greater_equal, &
                o_less_equal, o_convert, o_negate, o_call
  use values, only: code_of, type_of, x_of, y_of, z_of, a_of, n_of, block_of, next_of, operand, operand_from, order, &
                    order_count, first_of, end_kind, end_value, to_1, to_2, new_block, new_operands, make_value, link_last, &
                    grow, fact_of, lanes_of, wide_name, wide_used, c_phi, c_bits, c_select, c_rare, &
                    c_splat, c_reduce, c_wide, c_quiet, c_lane, c_pair, &
                    c_wide_call, wide_form, e_jump, e_branch, stands_before, is_fused
  use edges, only: add_from, add_operand
  use loops, only: front_of
  use processor, only: has_avx2, is_arm64
  use number_ranges, only: find_range, is_never_negative, has_32_bits
  use vector_loops, only: widest, r_fixed, r_linear, r_vector, r_mask, r_sum, r_ordered, role, need, lane, stride, twin, wide, &
                          uses, last_value, kept, rest, counter, limit, first_step, needs_last, steps, step_value, step_bytes, &
                          from_round, from_front, role_of, minus_zero, part_sum, most_terms, is_gathered
  use vector_lanes, only: together
  use vector_places, only: checks, check_store, check_other, is_strict
  implicit none
  private
  public :: build

  integer :: next_index                              ! what the counter that ends the new loop has in the next round
  integer, parameter :: most_splats = 40
  integer :: splats, splat_of(most_splats), splat_lane(most_splats), splat_value(most_splats)
  integer :: prepare_block                           ! in front of the new loop
  integer :: masks                                   ! 1 while the last rounds are written, which only use some lanes
  integer :: mask_for(8)                             ! by the bytes of a lane, 4 or 8
  !$omp threadprivate(next_index, splats, splat_of, splat_lane, splat_value, prepare_block, masks, mask_for)
  integer :: lanes_with_places, block_of_places, place_in_lane(4)      ! the addresses that were last taken out of lanes
  !$omp threadprivate(lanes_with_places, block_of_places, place_in_lane)
  integer, parameter :: least_rest = 3, least_work = 8       ! rounds and operations from which on masks are faster

contains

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
    lanes_with_places = 0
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
      if (v /= rest .and. role(v) /= r_sum .and. role(v) /= r_ordered) then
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
      if (is_gathered(v, h)) wide(v) = 0
      v = next_of(v)
    end do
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
        case (r_ordered)
          call write_ordered_sum(v, b, h)
        end select
      end if
      v = next_of(v)
    end do
  end subroutine write_round

  ! The last sum of a round stands for all: s + a + b becomes s + a1 + b1 + a2 + b2 ..., as the rounds one by one
  subroutine write_ordered_sum(v, b, h)
    integer, intent(in) :: v, b, h
    integer :: part(most_terms), upper(most_terms), code(most_terms), terms, w, x, term, k, i, total
    terms = 0
    w = v
    do while (code_of(w) /= c_phi)
      call part_sum(w, h, x, term)
      terms = terms + 1
      code(terms) = code_of(w)
      part(terms) = term
      w = x
    end do
    if (from_round(w, h) /= v) return
    do i = 1, terms
      x = in_lanes((part(i)), t_f64, 8, .false., b, h)
      part(i) = x
      upper(i) = 0
      if (together == 2) cycle
      part(i) = half_of(x, 0, b)
      upper(i) = half_of(x, 1, b)
    end do
    total = twin(w)
    do k = 0, together - 1
      do i = terms, 1, -1
        term = part(i)
        if (k >= 2) term = upper(i)
        x = made(b, c_lane, t_f64, term, 0)
        n_of(x) = mod(k, 2)
        total = made(b, (code(i)), t_f64, total, x)
      end do
    end do
    twin(v) = total
  end subroutine write_ordered_sum

  function half_of(x, half, b) result(w)
    integer, intent(in) :: x, half, b
    integer :: w
    w = made(b, c_lane, t_f64, x, 0)
    n_of(w) = half
    lanes_of(w) = 2
  end function half_of

  ! Masks exist for numbers of 4 and 8 bytes. A masked store costs up to 12 cycles, so there has to be something to calculate. Real
  ! numbers are left out, because the lanes without a number could set the flags of IEEE arithmetic
  function takes_mask(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: v, work
    answer = .false.
    if (needs_last .or. is_arm64) return             ! ARM has no loads and stores with masks
    work = 0
    v = first_of(h)
    do while (v > 0)
      if (is_gathered(v, h)) return                  ! a lane without a number would have no address
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_load .or. code_of(v) == o_store) then
        if (type_bytes(type_of(v)) < 4) return
      else if (role(v) == r_vector .or. role(v) == r_mask) then
        if (type_is_real(type_of(v))) return
        if (code_of(v) == o_convert .and. type_is_real(a_of(v))) return
        work = work + 1
      else if (role(v) == r_sum .or. role(v) == r_ordered) then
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
    if (has_avx2 .or. is_arm64) then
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
      else if (role(v) == r_ordered) then
        w = twin(v)
        next = twin(from_round(v, h))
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
      else if (role(v) == r_ordered) then
        x = twin(from_round(v, h))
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
    if (is_gathered(v, h)) then
      if (wide(v) == 0) call write_gathered(v, b, h) ! otherwise its neighbour has
      return
    else if (code == o_load .or. code == o_store) then
      x = scalar((x_of(v)), b, h)
      y = 0
      if (code == o_store) y = in_lanes((y_of(v)), type, bytes, .false., b, h)
      z = 0
      if (masks > 0) z = mask_for(type_bytes(type))
      if (z_of(v) > 0) then
        w = in_lanes((z_of(v)), type, bytes, .true., b, h)
        if (z > 0) w = lanes_value(b, o_and, bytes, w, z)
        z = w
      end if
      w = make_value(code, type, x, y, n_of(v))
      fact_of(w) = fact_of(v)
      lanes_of(w) = together
      z_of(w) = z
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
        y = splat(whole(prepare_block, type_of_lane(bytes, .true.), -1_int64), bytes)
      end if
      w = lanes_value(b, code, bytes, x, y)
    else if (code == c_bits) then                    ! the same register
      w = in_lanes((x_of(v)), (a_of(v)), bytes, .false., b, h)
    else if (code == c_rare) then
      x = in_lanes((x_of(v)), type, bytes, .false., b, h)
      y = in_lanes((y_of(v)), type, bytes, .false., b, h)
      z = in_lanes((z_of(v)), type, bytes, .true., b, h)
      w = lanes_value(b, code, bytes, x, y)
      type_of(w) = type
      z_of(w) = z
      a_of(w) = a_of(v)
      n_of(w) = n_of(v)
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
    else if (code == o_multiply .and. bytes == 8 .and. power_of_factor(v) > 0) then
      x = in_lanes((x_of(v)), type, bytes, .false., b, h)
      w = lanes_value(b, o_shift_left, bytes, x, 0)
      n_of(w) = power_of_factor(v)
    else
      x = in_lanes((x_of(v)), type, bytes, .false., b, h)
      y = 0
      if (y_of(v) > 0) y = in_lanes((y_of(v)), type, bytes, .false., b, h)
      w = lanes_value(b, code, bytes, x, y)
      if (type_is_real(type)) type_of(w) = type
      if (type_is_real(type) .and. n_of(v) == is_fused) n_of(w) = is_fused
      if (code == o_multiply .and. bytes == 8 .and. .not. type_is_real(type)) then      ! n = 2: x also has only 32 bits
        n_of(w) = 1
        if (has_32_bits((x_of(v)))) n_of(w) = 2
      end if
    end if
    wide(v) = w
  end subroutine write_vector

  function power_of_factor(v) result(power)          ! of 2 in a product of integers, 0: none
    integer, intent(in) :: v
    integer :: power
    power = 0
    if (type_is_real(type_of(v))) return
    if (code_of(y_of(v)) /= o_constant) return
    do power = 1, 30
      if (n_of(y_of(v)) == ishft(1_int64, power)) return
    end do
    power = 0
  end function power_of_factor

  subroutine write_gathered(v, b, h)                 ! one load for each lane, or for each lane of v and of the next 8 bytes
    integer, intent(in) :: v, b, h
    integer :: partner, low, high, x, y
    partner = neighbour_of(v, h)
    if (partner == 0) then
      wide(v) = all_lanes(v, 1, b, h)
      return
    end if
    low = v
    if (n_of(partner) < n_of(v)) low = partner
    high = v + partner - low
    x = all_rows(low, 1, b, h)
    y = all_rows(low, 2, b, h)
    wide(low) = made(b, c_pair, t_f64, x, y)
    wide(high) = made(b, c_pair, t_f64, x, y)
    lanes_of(wide(low)) = together
    lanes_of(wide(high)) = together
    n_of(wide(low)) = 1
    n_of(wide(high)) = 2
  end subroutine write_gathered

  function neighbour_of(v, h) result(w)              ! a load that no one has written yet, 8 bytes away from v. 0: none
    integer, intent(in) :: v, h
    integer :: w
    w = first_of(h)
    do while (w > 0)
      if (is_gathered(w, h) .and. x_of(w) == x_of(v) .and. abs(n_of(w) - n_of(v)) == 8 .and. wide(w) == 0) return
      w = next_of(w)
    end do
  end function neighbour_of

  function all_lanes(v, first, b, h) result(w)       ! a number for each
    integer, intent(in) :: v, first, b, h
    integer :: w, k, half, x, y
    w = 0
    do k = first, together, 2
      x = load_of_lane(v, k, 0, b, h)
      y = load_of_lane(v, k + 1, 0, b, h)
      half = made(b, c_pair, t_f64, x, y)
      lanes_of(half) = 2
      w = beside(w, half, b)
    end do
  end function all_lanes

  function all_rows(v, first, b, h) result(w)        ! of every second lane two numbers
    integer, intent(in) :: v, first, b, h
    integer :: w, k, x
    w = 0
    do k = first, together, 2
      x = load_of_lane(v, k, 2, b, h)
      w = beside(w, x, b)
    end do
  end function all_rows

  function beside(x, y, b) result(w)                 ! two halves. x = 0: only y
    integer, intent(in) :: x, y, b
    integer :: w
    w = y
    if (x == 0) return
    w = made(b, c_pair, t_f64, x, y)
    lanes_of(w) = 4
  end function beside

  function load_of_lane(v, k, lanes, b, h) result(w) ! from the address in lane k. Integers, too, are t_f64: only their bits count
    integer, intent(in) :: v, k, lanes, b, h
    integer :: w, x, part
    x = in_lanes((x_of(v)), t_i64, 8, .false., b, h)
    if (x /= lanes_with_places .or. b /= block_of_places) then
      do part = 1, 4
        place_in_lane(part) = 0
      end do
    end if
    lanes_with_places = x
    block_of_places = b
    if (place_in_lane(k) == 0) then
      part = x
      if (k == 3) part = half_of(x, 1, b)
      if (k == 4) part = x_of(place_in_lane(3))      ! the lanes come in order, or the third before the fourth
      place_in_lane(k) = made(b, c_lane, t_u64, part, 0)
      n_of(place_in_lane(k)) = mod(k - 1, 2)
    end if
    w = made(b, o_load, t_f64, place_in_lane(k), 0)
    n_of(w) = n_of(v)
    fact_of(w) = fact_of(v)
    lanes_of(w) = lanes
  end function load_of_lane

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

end module vector_code
