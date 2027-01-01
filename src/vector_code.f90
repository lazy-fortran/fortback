! The new loop with several rounds at once. It stands in front of the old one, which does what is left.
module vector_code
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, type_is_signed, t_i8, t_i16, t_i32, t_i64, t_u8, t_u64, t_f64, o_constant, o_load, &
                o_store, o_add, o_subtract, o_multiply, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_equal, o_not_equal, &
                o_greater_equal, o_less_equal, o_convert, o_negate, o_call, o_divide, o_square_root
  use values, only: code_of, type_of, x_of, y_of, z_of, a_of, n_of, block_of, next_of, operand, operand_from, order, &
                    order_count, first_of, end_kind, end_value, to_1, to_2, new_block, new_operands, make_value, link_last, &
                    grow, fact_of, lanes_of, wide_name, wide_used, c_phi, c_bits, c_select, c_rare, &
                    c_splat, c_reduce, c_wide, c_quiet, c_lane, c_pair, &
                    c_wide_call, wide_form, e_jump, e_branch, stands_before, is_fused, is_rounded, is_constant, &
                    same_as, link_before, unlink
  use edges, only: add_from, add_operand
  use loops, only: front_of
  use processor, only: has_avx2, is_arm64
  use number_ranges, only: find_range, is_never_negative, has_32_bits
  use vector_loops, only: widest, r_fixed, r_linear, r_vector, r_mask, r_sum, r_ordered, role, need, lane, stride, twin, wide, &
                          uses, last_value, begun, kept, rest, counter, limit, first_step, needs_last, needs_sums, &
                          steps, step_value, &
                              step_bytes, &
                          from_round, from_front, role_of, minus_zero, part_sum, most_terms, is_gathered, is_spread, partner_of, &
                          r_strided, step_of
  use vector_lanes, only: together
  use vector_steps, only: choose_order, round_of, stays_together, has_steps, load_steps, store_steps, place_in_round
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
  integer, allocatable :: other(:)                   ! what wide is for the first of two rounds side by side, for the second
  !$omp threadprivate(other)
  !$omp threadprivate(next_index, splats, splat_of, splat_lane, splat_value, prepare_block, masks, mask_for)
  integer :: lanes_with_places, block_of_places, place_in_lane(4)      ! the addresses that were last taken out of lanes
  !$omp threadprivate(lanes_with_places, block_of_places, place_in_lane)
  integer, parameter :: least_rest = 3, least_work = 8       ! rounds and operations from which on masks are faster

  ! The unrolled loop
  integer :: pass                                    ! rounds of h in one of the new loop that is written: together or more
  integer :: copy                                    ! of the round, from 0 on
  integer, parameter :: most_sums = 4, most_copies = 4, most_left = 24
  integer :: left_count, left_value(most_left)       ! what the phis of the next loop get from it, in the order of open_phis
  !$omp threadprivate(pass, copy, left_count, left_value)

contains

  !
  !   front:   enough rounds?                      otherwise h
  !   ask:     does the processor have the instructions, and does no store meet other memory?      otherwise h
  !   prepare: the same number in all lanes
  !   loop
  !   behind:  sums, are there rounds left?        otherwise the exit of h
  !
  ! If only sums are needed behind the loop, both exits meet in one more block, where each sum comes from h or from behind.
  ! If nothing behind the loop needs values from it and it calculates enough, the rest is one more round with a mask, and h is only
  ! for processors without AVX2 and for memory that overlaps:
  !
  !   front:   at least least_rest rounds?         otherwise h
  !   prepare: enough for the loop?                otherwise some
  !   behind:  are there rounds left?              otherwise done
  !   some:    the last rounds
  !   done:    the exit of h
  !
  ! A short loop gets another one in front, which does several rounds of it in one, with a sum for each. It leaves at least one
  ! round, so that nothing else changes:
  !
  !   prepare: enough for the unrolled loop?       otherwise loop
  !   ready:   its last counter
  !   big:     the unrolled loop
  !   joined:  one sum of all, then loop

  subroutine build(h)
    integer, intent(in) :: h
    integer :: front, question, prepare, loop, behind, exit_block, v, count, least, k, new_rest, now_rest, type, left, index
    integer :: copies, joined, more
    logical :: has_mask
    wide_used = .true.
    front = front_of(h)
    exit_block = to_1(h)
    if (exit_block == h) exit_block = to_2(h)
    call choose_order(h)
    has_mask = takes_mask(h)
    copies = 1
    if (.not. has_mask .and. .not. has_steps(h)) copies = copies_for(h)
    k = 0
    if (copies > 1) k = 3
    more = 0
    if (needs_sums .and. .not. needs_last) more = 1
    call new_blocks(h, 4 + k + more, question)
    prepare = question + 1
    joined = question + 4
    loop = question + 2 + k
    behind = question + 3 + k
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
    masks = 0
    copy = 0
    left_count = 0
    if (copies > 1) call write_unrolled(h, prepare, loop, count, least, copies)
    pass = together
    k = 0
    if (needs_last) k = 1
    call find_ends(h, prepare, count, k, left, index)
    call open_phis(h, prepare, loop)
    call open_ramps(h, prepare, loop)
    if (rest > 0) then
      now_rest = twin(rest)
    else
      now_rest = new_phi(loop, prepare, type, count)
    end if
    call write_round(loop, h)
    new_rest = made(loop, o_add, type, now_rest, whole(loop, type, int(-together, int64)))
    call close_phis(h, loop, new_rest, index)
    call close_ramps(h, loop)
    if (rest == 0) call close_phi(now_rest, loop, new_rest)
    if (left_count > 0) call add_left(h, joined, now_rest)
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
    if (more == 1) then
      call join_sums(h, behind, behind + 1, exit_block)
      return
    end if
    k = 0
    v = first_of(exit_block)
    if (v > 0) then
      if (code_of(v) == c_phi) k = 1
    end if
    if (k == 1) call add_from(exit_block, h, behind)
  end subroutine build

  ! The block both goes to the exit. What a sum has there is new: h keeps a copy of its last operation for itself
  subroutine join_sums(h, behind, both, exit_block)
    integer, intent(in) :: h, behind, both, exit_block
    integer :: v, w, next, k, from_lanes
    to_1(behind) = both
    if (to_1(h) == exit_block) then
      to_1(h) = both
    else
      to_2(h) = both
    end if
    end_kind(both) = e_jump
    to_1(both) = exit_block
    v = first_of(exit_block)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (operand_from(k) == h) operand_from(k) = both
      end do
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (role(v) == r_sum .or. role(v) == r_ordered) then
        next = from_round(v, h)
        w = make_value((code_of(next)), (type_of(next)), (x_of(next)), (y_of(next)), (n_of(next)))
        a_of(w) = a_of(next)
        z_of(w) = z_of(next)
        call link_before(w, next)
        from_lanes = 0
        do k = x_of(v), x_of(v) + y_of(v) - 1
          if (operand_from(k) == behind) from_lanes = operand(k)
          if (operand_from(k) == h) operand(k) = w
        end do
        k = new_phi(both, behind, (type_of(next)), from_lanes)
        call close_phi(k, h, w)
        same_as(next) = k
        call unlink(next)
      end if
      v = next_of(v)
    end do
  end subroutine join_sums

  ! How many rounds of the new loop one of the unrolled loop does. 1: none, because other things than its end take the time
  function copies_for(h) result(copies)
    integer, intent(in) :: h
    integer :: copies, v, work, sums, phis
    integer(int64) :: rounds
    copies = 1
    work = 0
    sums = 0
    phis = 1
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == c_phi) phis = phis + 1
      if (is_ramp(v, h)) phis = phis + 1
      if (role(v) == r_ordered .or. role(v) == r_strided .or. is_gathered(v, h)) return
      if (code_of(v) == o_store .and. .not. is_arm64) return            ! Zen 3 stores faster without it
      if (role(v) == r_sum .and. code_of(v) == c_phi) sums = sums + 1
      if (role(v) == r_vector .or. role(v) == r_mask) then
        if (code_of(v) == o_call .or. code_of(v) == c_rare .or. code_of(v) == o_divide .or. code_of(v) == o_square_root) return
        work = work + 1
      end if
      v = next_of(v)
    end do
    if (sums > most_sums .or. phis > most_left) return
    if (work <= 12) copies = 2
    if (work <= 6) copies = most_copies
    if (sums > 0 .and. .not. is_arm64) copies = min(copies, 8/sums)     ! each needs a register
    if (rest > 0) then                               ! the loop may be too short, if its rounds are known
      v = from_front(rest, h)
      if (.not. is_constant(v)) return
      rounds = n_of(v)
    else
      v = from_front(counter, h)
      if (.not. is_constant(v) .or. .not. is_constant(limit)) return
      rounds = n_of(limit) - n_of(v) + 1 - first_step
    end if
    do while (copies > 1 .and. rounds <= (copies + 1)*together)
      copies = copies/2
    end do
  end function copies_for

  ! What round k of the unrolled loop begins with, from 0 on. origin and start: the phis
  subroutine begin_copy(h, b, k, origin, start)
    integer, intent(in) :: h, b, k
    integer, intent(in) :: origin(:), start(:)
    integer :: v, i, sum
    copy = k
    i = 0
    sum = k*most_sums
    v = first_of(h)
    do while (v > 0)
      if (is_ramp(v, h) .and. k > 0) then
        call next_ramp(v, b)
      else if (role(v) /= r_linear) then
        wide(v) = 0
      end if
      if (k == 1) begun(v) = twin(v)
      twin(v) = 0
      if (code_of(v) == c_phi) then
        i = i + 1
        twin(v) = origin(i)
        if (role(v) == r_linear .and. k > 0) then
          twin(v) = made(b, o_add, (type_of(v)), (origin(i)), whole(b, (type_of(v)), k*together*stride(v)))
        end if
        if (role(v) == r_sum) then
          sum = sum + 1
          wide(v) = start(sum)
        end if
      end if
      v = next_of(v)
    end do
  end subroutine begin_copy

  subroutine next_ramp(v, b)                         ! the numbers of the next round
    integer, intent(in) :: v, b
    integer :: step
    step = splat(whole(prepare_block, t_i64, together*stride(v)), (lane(v)))
    wide(v) = lanes_value(b, o_add, (lane(v)), (wide(v)), step)
  end subroutine next_ramp

  ! The phis of the loop also get what the unrolled one leaves
  subroutine add_left(h, joined, now_rest)
    integer, intent(in) :: h, joined, now_rest
    integer :: v, w, i
    i = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      i = i + 1
      w = twin(v)
      if (role(v) == r_sum) w = wide(v)
      call add_operand(w, (left_value(i)), joined)
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      if (is_ramp(v, h)) then
        i = i + 1
        call add_operand((wide(v)), (left_value(i)), joined)
      end if
      v = next_of(v)
    end do
    if (rest == 0) call add_operand(now_rest, (left_value(i + 1)), joined)
  end subroutine add_left

  subroutine write_unrolled(h, prepare, loop, count, least, copies)
    integer, intent(in) :: h, prepare, loop, count, least, copies
    integer :: ready, big, joined, type, left, index, now_rest, new_rest, k, v, i, sums, x, next
    integer :: start(most_sums*most_copies), total(most_sums*most_copies), origin(most_left), phis
    integer :: ramp_phi(most_left)
    type = type_of(count)
    ready = prepare + 1
    big = prepare + 2
    joined = prepare + 3
    pass = copies*together
    end_kind(prepare) = e_branch
    end_value(prepare) = compared(prepare, o_greater_equal, type, count, whole(prepare, type, int(pass + least, int64)))
    to_1(prepare) = ready
    to_2(prepare) = loop
    end_kind(ready) = e_jump
    to_1(ready) = big
    call find_ends(h, ready, count, least, left, index)
    call open_phis(h, ready, big)
    call open_ramps(h, ready, big)
    if (rest > 0) then
      now_rest = twin(rest)
    else
      now_rest = new_phi(big, ready, type, count)
    end if
    sums = 0                                         ! the same phis of the sums for each copy
    phis = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      phis = phis + 1
      origin(phis) = twin(v)
      if (role(v) == r_sum) then
        sums = sums + 1
        start(sums) = wide(v)
        do k = 1, copies - 1
          i = sums + k*most_sums
          start(i) = new_phi(big, ready, (type_of(wide(v))), (operand(x_of(wide(v)))))
          lanes_of(start(i)) = together
        end do
      end if
      v = next_of(v)
    end do
    i = 0
    v = first_of(h)
    do while (v > 0)
      if (is_ramp(v, h)) then
        i = i + 1
        ramp_phi(i) = wide(v)
      end if
      v = next_of(v)
    end do
    do k = 0, copies - 1
      if (k > 0) call begin_copy(h, big, k, origin, start)
      call write_round(big, h)
      i = k*most_sums
      v = first_of(h)
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        if (role(v) == r_sum) then
          i = i + 1
          total(i) = wide(from_round(v, h))
        end if
        v = next_of(v)
      end do
    end do
    call begin_copy(h, big, 0, origin, start)
    new_rest = made(big, o_add, type, now_rest, whole(big, type, int(-pass, int64)))
    i = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      left_count = left_count + 1
      if (role(v) == r_sum) then
        i = i + 1
        do k = 0, copies - 1
          call close_phi((start(i + k*most_sums)), big, (total(i + k*most_sums)))
        end do
        next = from_round(v, h)
        x = total(i)
        do k = 1, copies - 1
          x = lanes_value(joined, code_of(next), lane(v), x, total(i + k*most_sums))
          if (type_is_real(type_of(v))) type_of(x) = type_of(v)
        end do
        left_value(left_count) = x
      else
        next = new_rest
        if (v /= rest) next = made(big, o_add, type_of(v), twin(v), whole(big, type_of(v), pass*stride(v)))
        if (v == index) next_index = next
        call close_phi((twin(v)), big, next)
        left_value(left_count) = next
      end if
      v = next_of(v)
    end do
    i = 0
    v = first_of(h)
    do while (v > 0)
      if (is_ramp(v, h)) then
        i = i + 1
        call next_ramp(v, big)
        call close_phi((ramp_phi(i)), big, (wide(v)))
        left_count = left_count + 1
        left_value(left_count) = wide(v)
      end if
      v = next_of(v)
    end do
    if (rest == 0) then
      call close_phi(now_rest, big, new_rest)
      left_count = left_count + 1
      left_value(left_count) = new_rest
    end if
    end_kind(big) = e_branch
    if (index > 0) then
      end_value(big) = compared(big, o_not_equal, (type_of(index)), next_index, (last_value(index)))
    else
      end_value(big) = compared(big, o_greater_equal, type, new_rest, whole(big, type, int(pass + least, int64)))
    end if
    to_1(big) = big
    to_2(big) = joined
    end_kind(joined) = e_jump
    to_1(joined) = loop
    v = first_of(h)
    do while (v > 0)                                 ! the next loop begins anew
      twin(v) = 0
      wide(v) = 0
      v = next_of(v)
    end do
  end subroutine write_unrolled

  ! What is known in front of the loop: the rounds that it leaves over, at least this many, last_value of each linear phi, and index:
  ! the one whose last value ends the loop, so that no other counter is needed. 0: none
  subroutine find_ends(h, b, count, least, left, index)
    integer, intent(in) :: h, b, count, least
    integer, intent(out) :: left, index
    integer :: v, done, type, rounds
    type = type_of(count)
    left = count
    if (least > 0) left = made(b, o_add, type, count, whole(b, type, int(-least, int64)))
    left = made(b, o_and, type, left, whole(b, type, int(pass - 1, int64)))
    if (least > 0) left = made(b, o_add, type, left, whole(b, type, int(least, int64)))
    done = made(b, o_subtract, type, count, left)
    index = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (v /= rest .and. role(v) == r_linear) then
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
    if (stays_together) then
      call write_two_rounds(b, h)
      return
    end if
    v = first_of(h)
    do while (v > 0)
      if (is_gathered(v, h) .or. is_spread(v, h)) wide(v) = 0
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) then
        select case (role_of(v, h))
        case (r_linear, r_strided)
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

  ! Each operation once for this round and once for the next. wide and other have their results. Of two stores that go together
  ! the second one writes both, round by round, so that each round has its two parts side by side
  subroutine write_two_rounds(b, h)
    integer, intent(in) :: b, h
    integer :: v, w, k
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_store) wide(v) = 0
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      call grow(other, v)
      if (code_of(v) /= c_phi .and. (role_of(v, h) == r_linear .or. role_of(v, h) == r_strided)) then
        w = scalar(v, b, h)
      else if (role_of(v, h) == r_vector) then
        w = 0
        if (code_of(v) == o_store) w = partner_of(v)
        if (w > 0) then
          if (wide(w) == 0) then
            wide(v) = v                                ! the second one writes both
          else
            do k = 0, 1
              call write_in_round(k, w, b, h)
              call write_in_round(k, v, b, h)
            end do
          end if
        else
          call write_in_round(0, v, b, h)
          call write_in_round(1, v, b, h)
        end if
      end if
      v = next_of(v)
    end do
  end subroutine write_two_rounds

  subroutine write_in_round(k, v, b, h)
    integer, intent(in) :: k, v, b, h
    integer :: w, x
    integer(int64) :: distance
    distance = 0
    if ((code_of(v) == o_load .or. code_of(v) == o_store) .and. role_of(x_of(v), h) == r_linear) then
      x = scalar((x_of(v)), b, h)
      distance = k*stride(x_of(v))
    else
      x = in_round(k, (x_of(v)), b, h)
    end if
    w = in_round(k, (y_of(v)), b, h)
    w = make_value(code_of(v), type_of(v), x, w, n_of(v) + distance)
    a_of(w) = a_of(v)
    fact_of(w) = fact_of(v)
    call link_last(b, w)
    if (k == 0) wide(v) = w
    if (k == 1) other(v) = w
  end subroutine write_in_round

  function in_round(k, x, b, h) result(w)            ! operand x in this round or, with k = 1, in the next
    integer, intent(in) :: k, x, b, h
    integer :: w
    w = x
    if (x == 0) return
    if (role_of(x, h) == r_vector) then
      w = wide(x)
      if (k == 1) w = other(x)
      return
    end if
    w = scalar(x, b, h)
    if (k == 1 .and. role_of(x, h) == r_strided) w = strided(k, x, b, h)
    if (k == 1 .and. role_of(x, h) == r_linear) w = made(b, o_add, type_of(x), w, whole(b, type_of(x), (stride(x))))
  end function in_round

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
    if (needs_last .or. needs_sums .or. is_arm64 .or. has_steps(h)) return       ! ARM has no loads and stores with masks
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
    integer :: i, s, m, a, b, c, d, answer, rounds, first_end, second_end
    integer(int64) :: step, other, reach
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
      step = stride(x_of(s))
      other = 0
      if (role_of((x_of(m)), h) /= r_fixed) other = stride(x_of(m))
      if (type_bytes(type_of(s)) == type_bytes(type_of(m)) .and. step == other) then
        reach = max(int(widest, int64), together*abs(step))
        d = made(question, o_subtract, t_u64, a, b)
        if (code_of(m) == o_load .and. .not. is_strict(i) .and. step > 0 .and. stands_before(m, s)) then
          d = made(question, o_add, t_u64, d, whole(question, t_u64, -1_int64))
          c = compared(question, o_greater_equal, t_u64, d, whole(question, t_u64, reach - 1))
        else
          d = made(question, o_add, t_u64, d, whole(question, t_u64, reach - 1))
          c = compared(question, o_greater_equal, t_u64, d, whole(question, t_u64, 2*reach - 1))
        end if
      else                                           ! one lies completely in front of the other
        if (rounds == 0) then
          rounds = count
          if (type_of(count) /= t_i64) rounds = long(question, count)
        end if
        call find_ends_of_places(question, rounds, step, bytes_with_partner(s), a, first_end)
        call find_ends_of_places(question, rounds, other, bytes_with_partner(m), b, second_end)
        c = compared(question, o_less_equal, t_u64, first_end, b)
        d = compared(question, o_less_equal, t_u64, second_end, a)
        c = made(question, o_or, t_i32, c, d)
      end if
      answer = made(question, o_and, t_i32, answer, c)
    end do
    end_kind(question) = e_branch
    end_value(question) = answer
  end subroutine ask_memory

  function bytes_with_partner(v) result(bytes)       ! of a load or store, or of both parts of a complex number
    integer, intent(in) :: v
    integer :: bytes
    bytes = type_bytes(type_of(v))
    if (partner_of(v) > 0) bytes = 2*bytes
  end function bytes_with_partner

  subroutine find_ends_of_places(b, rounds, step, bytes, low, high)        ! low: the place in the first round, then the lowest one
    integer, intent(in) :: b, rounds, bytes
    integer(int64), intent(in) :: step
    integer, intent(inout) :: low
    integer, intent(out) :: high
    integer :: length
    if (step == 0) then
      high = made(b, o_add, t_u64, low, whole(b, t_u64, int(bytes, int64)))
      return
    end if
    length = made(b, o_multiply, t_i64, rounds, whole(b, t_i64, abs(step)))
    if (step > 0) then
      high = made(b, o_add, t_u64, low, length)
    else
      high = made(b, o_add, t_u64, low, whole(b, t_u64, -step))
      low = made(b, o_subtract, t_u64, high, length)
    end if
  end subroutine find_ends_of_places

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
    answer = role_of(v, h) == r_linear .and. lane(v) > 0 .and. .not. stays_together
  end function is_ramp

  function ramp(first, v, b) result(w)               ! first: the value of the first lane in all lanes
    integer, intent(in) :: first, v, b
    integer :: w, k, bits
    integer(int64) :: packed
    packed = 0
    do k = 0, together - 1                           ! the distances, one byte each
      packed = ior(packed, ishft(iand(round_of(k)*stride(v), 255_int64), 8*k))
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
        w = ramp(splat(first_value(v, prepare_block, h), (lane(v))), v, prepare_block)     ! as splat does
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
        if (role(v) == r_strided) then
          next = strided(together, v, loop, h)
          last_value(v) = next                       ! the loop itself has it at its end
        else
          next = made(loop, o_add, type_of(v), w, whole(loop, type_of(v), together*stride(v)))
        end if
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

  recursive function strided(k, v, b, h) result(w)   ! the value v, which grows by a step from run time, in the round k from 0 on
    integer, intent(in) :: k, v, b, h
    integer :: w, x, y, step
    if (k == 0 .or. role_of(v, h) /= r_strided) then
      w = scalar(v, b, h)
    else if (code_of(v) == c_phi) then
      step = step_of(v)
      if (k > 1) step = made(prepare_block, o_multiply, type_of(v), step, whole(prepare_block, type_of(v), int(k, int64)))
      w = made(b, o_add, type_of(v), twin(v), step)
    else
      x = strided(k, (x_of(v)), b, h)
      y = strided(k, (y_of(v)), b, h)
      w = made(b, code_of(v), type_of(v), x, y)
      n_of(w) = n_of(v)
    end if
  end function strided

  ! The address of a load or store. In an unrolled round all copies take that of the first one, with another distance
  subroutine find_address(v, b, h, x, distance)
    integer, intent(in) :: v, b, h
    integer, intent(out) :: x
    integer(int64), intent(out) :: distance
    distance = 0
    if (copy > 0 .and. role_of(v, h) == r_linear) then
      x = begun(v)
      distance = copy*together*stride(v)
      if (x > 0) return
      distance = 0
    end if
    x = scalar(v, b, h)
  end subroutine find_address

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

  function truth_in_lanes(x, type, bytes, b, h) result(w)      ! all bits of a lane are 1 or 0
    integer, intent(in) :: x, type, bytes, b, h
    integer :: w
    if (role_of(x, h) == r_mask) then
      w = in_lanes(x, type, bytes, .true., b, h)
    else
      w = splat(whole(prepare_block, type_of_lane(bytes, .true.), -n_of(x)), bytes)
    end if
  end function truth_in_lanes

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
    integer(int64) :: distance
    code = code_of(v)
    type = type_of(v)
    bytes = lane(v)
    if (is_gathered(v, h)) then
      if (wide(v) == 0) call write_gathered(v, b, h) ! otherwise its neighbour has
      return
    else if (is_spread(v, h)) then
      call write_steps(v, b, h)
      return
    else if (code == o_load .or. code == o_store) then
      call find_address((x_of(v)), b, h, x, distance)
      y = 0
      if (code == o_store) y = in_lanes((y_of(v)), type, bytes, .false., b, h)
      z = 0
      if (masks > 0) z = mask_for(type_bytes(type))
      if (z_of(v) > 0) then
        w = in_lanes((z_of(v)), type, bytes, .true., b, h)
        if (z > 0) w = lanes_value(b, o_and, bytes, w, z)
        z = w
      end if
      w = make_value(code, type, x, y, n_of(v) + distance)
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
      x = truth_in_lanes((x_of(v)), type, bytes, b, h)
      y = truth_in_lanes((y_of(v)), type, bytes, b, h)
      z = 0
      if (code == c_select) z = in_lanes((z_of(v)), type, bytes, .true., b, h)
      w = lanes_value(b, code, bytes, x, y)
      z_of(w) = z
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
      n_of(w) = n_of(y_of(v))                        ! can be more than the lane has if the number needs no more
      if (code == o_shift_right .and. .not. is_never_negative((x_of(v)), type)) n_of(w) = min(n_of(w), 8_int64*bytes - 1)
      if (n_of(w) >= 8*bytes) then
        w = splat(whole(prepare_block, t_i32, 0_int64), bytes)
      else if (code == o_shift_right) then
        if (is_never_negative((x_of(v)), type)) then
          type_of(w) = type_of_lane(bytes, .false.)
        else if (bytes == 8 .and. type_is_signed(type) .and. .not. is_arm64) then
          call spread_sign(w, b)
        end if
      end if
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
      if (type_is_real(type) .and. (n_of(v) == is_fused .or. n_of(v) == is_rounded)) n_of(w) = n_of(v)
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

  subroutine write_steps(v, b, h)                    ! also for its partner
    integer, intent(in) :: v, b, h
    integer :: partner, x, y, z
    partner = partner_of(v)
    x = scalar((x_of(v)), b, h)
    if (code_of(v) == o_load) then
      if (wide(v) > 0) return
      call find_places(v, b, h)
      call load_steps(v, x, b, y, z)
      wide(v) = y
      if (partner > 0) wide(partner) = z
      return
    end if
    y = in_lanes((y_of(v)), (type_of(v)), 8, .false., b, h)
    z = 0
    if (partner > 0) then
      wide(v) = y
      if (wide(partner) == 0) return                 ! the second one stores both
      z = wide(partner)
    end if
    call find_places(v, b, h)
    call store_steps(v, x, y, z, b)
  end subroutine write_steps

  subroutine find_places(v, b, h)
    integer, intent(in) :: v, b, h
    integer :: k
    if (role_of(x_of(v), h) /= r_strided) return
    do k = 1, together
      place_in_round(k) = strided(k - 1, (x_of(v)), b, h)
    end do
  end subroutine find_places

  ! AVX2 shifts 8 bytes to the right only without their sign. With m, the place of the sign behind the shift: (x xor m) - m
  subroutine spread_sign(w, b)
    integer, intent(inout) :: w
    integer, intent(in) :: b
    integer :: m
    type_of(w) = type_of_lane(8, .false.)
    m = splat(whole(prepare_block, t_i64, ishft(1_int64, 63 - int(n_of(w)))), 8)
    w = lanes_value(b, o_xor, 8, w, m)
    w = lanes_value(b, o_subtract, 8, w, m)
  end subroutine spread_sign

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
