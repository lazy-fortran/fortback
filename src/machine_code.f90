! Writes the machine code for x86-64 of a procedure whose values have their registers. Each instruction is a line of bytes for A2.
module machine_code
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: put_text, put_hexadecimal, put_byte_to
  use names, only: name_table, put_name
  use ir, only: o_leading_zeros, o_multiply_high, o_smaller, o_larger, &
                type_bytes, type_is_real, type_is_signed, t_none, t_i8, t_i16, t_i32, t_i64, t_u8, t_u16, t_u32, t_u64, t_f32, &
                t_f64, o_constant, o_address, o_procedure_address, o_local, o_parameter, o_load, o_store, o_add, o_subtract, &
                o_multiply, o_divide, o_remainder, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_negate, o_equal, &
                o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal, o_convert, o_call, o_call_address, o_copy_memory, &
                o_clear_memory, o_square_root
  use values, only: grow_long, code_of, type_of, x_of, y_of, z_of, index_of, scale_of, n_of, a_of, next_of, operand, &
                    block_count, first_of, end_kind, end_value, end_type, to_1, to_2, case_first, case_count, case_number, &
                    case_to, order, order_count, frame_bytes, class_of, lanes_of, wide_name, c_splat, c_reduce, c_wide, c_quiet, &
                    c_fused, c_wide_call, c_second, c_pair, c_lane, c_swap, c_numbers, c_rare, c_given, is_commutative, &
                    wide_used, is_constant, is_short, grow, c_phi, c_bits, c_select, e_jump, e_branch, e_switch, e_return
  use value_facts, only: is_truth_of_choice
  use code_layout, only: goal, find_goals, end_of_loop, following, needs_frame, known_zeros, power_of, has_register, &
                         place_or_none, stands_in_slot, list_moves, next_move, drop_move, move_to, move_from, move_value, &
                         move_class, way_none, way_ring, way_made, are_dense, place_of, source_of, open_moves, add_place_move, &
                         bytes_for_calls, needs_base, argument, given_bits
  use register_calls, only: is_at_home
  use registers, only: register_of, slot_of, slots, given_slot, stays_given, has_wide_slots, is_folded, is_made_again, &
                       is_wide_number, needs_place, is_used, enter_block, leave_block, list_stays, stay_now, stay_register, &
                       loads_at, stores_at
  use edges, only: successors, successor, loop_depth, loop_head
  use a2_lines, only: a2_text, line, put_label, labels, write_address, makes_object, open_aside, close_aside, put_asides
  use instructions, only: vex, m_base, m_index, m_scale, m_distance, byte, number_bytes, end_line, begin_code, two, with_number, &
                          place_bytes, at_place, with_memory, is_wide_now, second_now, vex_operand, &
                          m_label, vex_two
  use processor, only: has_avx2, first_slot, kept, kept_count, argument_register, register_arguments
  use wide_code, only: long_now, wide_pair, wide_halves, wide_half, wide_twice, wide_swap, wide_lane, wide_lane_bits, &
                       wide_lanes_of_two, &
                       wide_multiply_short
  use wide_code, only: scratch, in_memory, wide_copy, wide_load, wide_store, wide_splat, wide_reduce, wide_operation, &
                       wide_shift, wide_compare, wide_select, wide_convert, wide_load_some, wide_store_some, wide_bits, &
                       wide_multiply_long, write_fused, wide_signs
  implicit none
  private
  public :: write_machine_code

  integer, parameter :: rax = 0, rcx = 1, rdx = 2, rsp = 4, rsi = 6, rdi = 7, r8 = 8, r15 = 15
  integer, parameter :: xmm0 = 16, xmm1 = 17
  ! Below r15: the place of the parameters, the registers of `kept` that are used, the slots, then the variables. So the bytes for the
  ! distance to a slot are few
  integer(int64) :: frame                            ! bytes of all this
  integer(int64) :: below                            ! for the arguments of calls
  logical :: has_base                                ! r15 points to the frame
  integer(int64) :: first_bytes                      ! in front of the slots
  integer :: flags_register, flags_wide, flags_length          ! what the last addition of -1 gave, and how long the text was then
  integer :: settled_value, settled_length           ! the value that went to memory last, and how long the text was then
  integer :: block_labels                            ! label of block b: block_labels + b
  integer, allocatable :: begins_wide(:)             ! 1: the upper halves of the registers are in use where the block begins
  integer :: numbers                                 ! real constants that stand behind the procedure
  integer(int64), allocatable :: number_of(:)
  integer, allocatable :: number_bytes_of(:), number_label(:)

contains

  subroutine write_machine_code(table)
    type(name_table), intent(in) :: table
    integer :: i, b, v, last
    first_bytes = 0
    do i = 1, kept_count
      if (is_used(kept(i))) first_bytes = first_bytes + 8
    end do
    if (has_wide_slots) first_bytes = iand(first_bytes + 8 + 31, -32_int64)       ! with that of the parameters
    frame = first_bytes + 8*slots
    if (needs_frame()) frame = frame + frame_bytes   ! no memory if all variables have become values
    frame = iand(frame + 15, -16_int64)
    below = bytes_for_calls()
    if (has_wide_slots) below = iand(below + frame + 31, -32_int64) - frame
    has_base = frame + below > 0
    if (.not. has_base) has_base = needs_base()
    if (has_base) call line('push t7')
    if (has_wide_slots) then                         ! r15 = a multiple of 32. Below it stands the place of the parameters
      call two(0, 1, 139, rax, rsp)
      call two(0, 1, 139, r15, rsp)
      call with_number(0, 1, 4, r15, -32_int64)
      call two(0, 1, 139, rsp, r15)
      call with_memory(0, 1, 137, rax, r15, -8_int64)
    else if (has_base) then
      call line('stack_to t7')
    end if
    if (frame + below > 0) call with_number(0, 1, 5, rsp, frame + below)
    call move_kept(137)
    numbers = 0
    settled_value = 0
    flags_length = -1
    block_labels = labels
    labels = labels + block_count
    is_wide_now = has_avx2                           ! the caller may have used the upper halves
    call write_arrival(table)
    call find_goals()
    call find_wide_blocks()
    last = 0
    do i = 1, order_count
      b = order(i)
      if (goal(b) /= b .and. i > 1) cycle
      if (makes_object .and. loop_head(b) == b) then
        last = end_of_loop(i)
        if (last > 0) call line('.loop')
      end if
      call put_label(':', block_labels + b)
      is_wide_now = begins_wide(b) == 1 .or. has_avx2
      call write_stays(b, .true.)
      call enter_block(b)
      v = first_of(b)
      do while (v > 0)
        if (lanes_of(v) > 0) is_wide_now = .true.
        if (code_of(v) /= c_phi) call write_value(v, table)
        if (code_of(v) == c_quiet) is_wide_now = has_avx2
        v = next_of(v)
      end do
      call write_end(b, following(i), table)
      call leave_block(b)
      if (i == last) call line('.again')
    end do
    is_wide_now = .false.
    call put_asides()
    call write_numbers()
  end subroutine write_machine_code

  subroutine write_arrival(table)                    ! of the parameters: from their registers to where they stay
    type(name_table), intent(in) :: table
    integer :: k, v, base
    integer(int64) :: first
    base = r15
    first = 16
    if (has_wide_slots) base = rax                   ! still the address of the parameters
    do k = 0, register_arguments - 1
      if (is_at_home(k + 1)) call with_memory(0, 1, 137, argument_register(k), base, first + 8*k)
    end do
    v = first_of(order(1))
    do while (v > 0)
      if (code_of(v) == c_given .and. n_of(v) == 1 .and. type_is_real(type_of(v)) .and. register_of(v) >= 0) &
        call copy(register_of(v), argument_register(a_of(v)), class_of(type_of(v)))
      v = next_of(v)
    end do
    call open_moves()
    v = first_of(order(1))
    do while (v > 0)
      if (code_of(v) == c_given .and. n_of(v) == 1 .and. (register_of(v) < 0 .or. .not. type_is_real(type_of(v)))) then
        if (register_of(v) >= 0 .or. slot_of(v) > 0) call add_place_move(place_of(v), argument_register(a_of(v)), v, 2)
      end if
      v = next_of(v)
    end do
    call write_moves(table)
  end subroutine write_arrival

  subroutine move_kept(code)                         ! the registers that a call keeps. 137: into the frame, 139: back
    integer, intent(in) :: code
    integer(int64) :: place
    integer :: i
    place = -8
    if (has_wide_slots) place = -16
    do i = 1, kept_count
      if (.not. is_used(kept(i))) cycle
      call with_memory(0, 1, code, kept(i), r15, place)
      place = place - 8
    end do
  end subroutine move_kept

  ! Where a block begins while the upper halves of the registers are in use: from the first operation with lanes to c_quiet
  subroutine find_wide_blocks()
    integer :: i, b, v, k, ends_wide
    logical :: is_changed
    call grow(begins_wide, block_count + 1)
    do i = 1, block_count
      begins_wide(i) = 0
    end do
    is_changed = wide_used
    do while (is_changed)
      is_changed = .false.
      do i = 1, order_count
        b = order(i)
        ends_wide = begins_wide(b)
        v = first_of(b)
        do while (v > 0)
          if (lanes_of(v) > 0) ends_wide = 1
          if (code_of(v) == c_quiet) ends_wide = 0
          v = next_of(v)
        end do
        if (ends_wide == 0) cycle
        do k = 1, successors(b)
          if (begins_wide(successor(b, k)) == 1) cycle
          begins_wide(successor(b, k)) = 1
          is_changed = .true.
        end do
      end do
    end do
  end subroutine find_wide_blocks

  ! ------ Real constants, which an instruction reads from behind the procedure

  subroutine write_numbers()                         ! the largest first, so that each stands at a multiple of its bytes
    integer :: i, k, bytes
    bytes = 0
    do i = 1, numbers
      bytes = max(bytes, number_bytes_of(i))
    end do
    if (makes_object .and. bytes > 0) then
      call put_text(a2_text, '.numbers ')
      call put_hexadecimal(a2_text, int(bytes, int64), 0)
      call put_byte_to(a2_text, 10)
    end if
    do while (bytes > 0)
      do i = 1, numbers
        if (number_bytes_of(i) /= bytes) cycle
        call put_label(':', number_label(i))
        if (bytes == 32) then
          do k = 1, 4
            call number_bytes(number_of(i), 8)
          end do
        else
          call number_bytes(number_of(i), bytes)
        end if
        call end_line()
      end do
      bytes = bytes/2
    end do
  end subroutine write_numbers

  function label_of_number(v) result(label)
    integer, intent(in) :: v
    integer :: label, i, bytes
    integer, parameter :: looked_at = 64             ! of the last ones, so that long lists of numbers take no longer
    bytes = type_bytes(type_of(v))
    do i = numbers, max(1, numbers - looked_at), -1
      if (number_of(i) == n_of(v) .and. number_bytes_of(i) == bytes) then
        label = number_label(i)
        return
      end if
    end do
    label = new_number((n_of(v)), type_bytes(type_of(v)))
  end function label_of_number

  function new_number(n, bytes) result(label)
    integer(int64), intent(in) :: n
    integer, intent(in) :: bytes
    integer :: label
    numbers = numbers + 1
    call grow_long(number_of, numbers)
    call grow(number_bytes_of, numbers)
    call grow(number_label, numbers)
    labels = labels + 1
    number_of(numbers) = n
    number_bytes_of(numbers) = bytes
    number_label(numbers) = labels
    label = labels
  end function new_number

  function label_of_pair(v, w) result(label)         ! two numbers of 8 bytes, one behind the other
    integer, intent(in) :: v, w
    integer :: label, i
    integer, parameter :: looked_at = 64
    do i = numbers - 1, max(1, numbers - looked_at), -1
      if (number_of(i) == n_of(v) .and. number_of(i + 1) == n_of(w) .and. number_bytes_of(i) + number_bytes_of(i + 1) == 16) then
        label = number_label(i)
        return
      end if
    end do
    label = new_number((n_of(v)), type_bytes(type_of(v)))
    i = new_number((n_of(w)), type_bytes(type_of(w)))
  end function label_of_pair

  function label_of_wide_number(v) result(label)     ! 32 bytes with the number in all lanes
    integer, intent(in) :: v
    integer :: label
    label = label_of_lanes((n_of(x_of(v))), type_bytes(type_of(v)))
  end function label_of_wide_number

  function label_of_lanes(lane, lane_bytes) result(label)
    integer(int64), intent(in) :: lane
    integer, intent(in) :: lane_bytes
    integer :: label, i, bytes
    integer(int64) :: n
    n = lane
    bytes = lane_bytes
    if (bytes < 8) n = iand(n, ishft(1_int64, 8*bytes) - 1)
    do while (bytes < 8)
      n = ior(n, ishft(n, 8*bytes))
      bytes = 2*bytes
    end do
    do i = numbers, max(1, numbers - 64), -1
      if (number_of(i) == n .and. number_bytes_of(i) == 32) then
        label = number_label(i)
        return
      end if
    end do
    label = new_number(n, 32)
  end function label_of_lanes

  subroutine load_wide_number(d, v)
    integer, intent(in) :: d, v
    integer :: size
    if (n_of(x_of(v)) == 0) then
      call vex_two(1, 0, 0, 0, 87, d, d, d)          ! vxorps, which clears the upper half too
      return
    end if
    size = 1
    if (lanes_of(v)*type_bytes(type_of(v)) <= 16) size = 0
    m_label = label_of_wide_number(v)
    call vex_operand(1, 1, 0, size, 16, d, 16)       ! vmovupd
  end subroutine load_wide_number

  subroutine load_pair(d, v, w)                      ! two constants into the lanes of d
    integer, intent(in) :: d, v, w
    integer :: label
    label = label_of_pair(v, w)
    call vex(1, 1, 0, 0, 16, d, 16, -1, 0)           ! vmovupd
    call byte(5 + 8*iand(d, 7))
    call put_label('>', label)
  end subroutine load_pair

  subroutine load_four(d, first)
    integer, intent(in) :: d, first
    integer :: label
    label = label_of_four(first)
    call vex(1, 1, 0, 1, 16, d, 16, -1, 0)           ! vmovupd
    call byte(5 + 8*iand(d, 7))
    call put_label('>', label)
  end subroutine load_four

  function label_of_four(first) result(label)        ! constants, by the place of the first one in operand
    integer, intent(in) :: first
    integer :: label, i, k
    label = 0
    do i = numbers - 3, max(1, numbers - 64), -1
      do k = 1, 4
        if (number_of(i + k - 1) /= n_of(operand(first + k - 1)) .or. number_bytes_of(i + k - 1) /= 8) exit
        if (k == 4) label = number_label(i)
      end do
      if (label > 0) exit
    end do
    if (label == 0) then
      label = new_number((n_of(operand(first))), (type_bytes(type_of(operand(first)))))
      do k = 2, 4
        i = new_number((n_of(operand(first + k - 1))), (type_bytes(type_of(operand(first + k - 1)))))
      end do
    end if
  end function label_of_four

  function is_in_table(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (code_of(v) == o_constant .and. type_is_real(type_of(v))) answer = n_of(v) /= 0 .and. lanes_of(v) == 0
  end function is_in_table

  subroutine with_real_constant(prefix, code, r, v)  ! register r and the constant v: [rip + distance]
    integer, intent(in) :: prefix, code, r, v
    integer :: label
    label = label_of_number(v)
    call begin_code(prefix, 0, code, r, -1, 0, .false.)
    call byte(5 + 8*iand(r, 7))
    call put_label('>', label)
  end subroutine with_real_constant

  ! ------ Values in registers

  function slot_place(s) result(distance)
    integer, intent(in) :: s
    integer(int64) :: distance
    distance = -(first_bytes + 8*s)
    if (s > given_slot) distance = s - given_slot
  end function slot_place

  subroutine copy(to, from, class)
    integer, intent(in) :: to, from, class
    if (to == from) return
    if (to >= 16 .and. from >= 16) then
      call two(0, 0, 3880, to, from)                 ! movaps
    else if (to >= 16) then
      call two(102, wide_of(class), 3950, to, from)  ! movd, movq
    else if (from >= 16) then
      call two(102, wide_of(class), 3966, from, to)
    else
      call two(0, wide_of(class), 139, to, from)
    end if
  end subroutine copy

  function wide_of(class) result(wide)
    integer, intent(in) :: class
    integer :: wide
    wide = 0
    if (class == 2 .or. class == 4) wide = 1
  end function wide_of

  function wide_type(type) result(wide)
    integer, intent(in) :: type
    integer :: wide
    wide = 0
    if (type_bytes(type) == 8) wide = 1
  end function wide_type

  function letter(type) result(prefix)               ! of operations with one real number
    integer, intent(in) :: type
    integer :: prefix
    prefix = 242
    if (type == t_f32) prefix = 243
  end function letter

  subroutine set_number(r, n, wide)
    integer, intent(in) :: r, wide
    integer(int64), intent(in) :: n
    if (n == 0) then
      call two(0, 0, 49, r, r)
    else if (wide == 1 .and. n < 0 .and. n >= -2147483647) then
      call begin_code(0, 1, 199, 0, -1, r, .false.)
      call byte(192 + iand(r, 7))
      call number_bytes(n, 4)
      call end_line()
    else if (wide == 1 .and. (n < 0 .or. n > 4294967295_int64)) then
      call begin_code(0, 1, 184 + iand(r, 7), 0, -1, r, .false.)
      call number_bytes(n, 8)
      call end_line()
    else
      call begin_code(0, 0, 184 + iand(r, 7), 0, -1, r, .false.)
      call number_bytes(n, 4)
      call end_line()
    end if
  end subroutine set_number

  function base_of(v, spare) result(r)               ! of a variable or parameter: r15 or the address of the parameters
    integer, intent(in) :: v, spare
    integer :: r
    r = r15
    if (code_of(v) /= o_parameter .or. .not. has_wide_slots) return
    r = spare
    call with_memory(0, 1, 139, r, r15, -8_int64)
  end function base_of

  function frame_place(v) result(distance)           ! of the address of a variable or parameter, from base_of
    integer, intent(in) :: v
    integer(int64) :: distance
    distance = n_of(v) - frame
    if (code_of(v) == o_parameter) distance = 16 + 8*a_of(v) + n_of(v)
  end function frame_place

  ! Writes a constant or an address into a register
  subroutine make_again(v, r, table)
    integer, intent(in) :: v, r
    type(name_table), intent(in) :: table
    if (code_of(v) == o_constant) then
      if (r < 16) then
        call set_number(r, n_of(v), wide_type(type_of(v)))
      else if (n_of(v) == 0) then
        call two(0, 0, 3927, r, r)                   ! xorps
      else
        call with_real_constant(letter((type_of(v))), 3856, r, v)              ! movss, movsd
      end if
    else if (code_of(v) == o_address .or. code_of(v) == o_procedure_address) then
      call write_address(r, code_of(v), (a_of(v)), (n_of(v)), table)
    else if (is_wide_number(v)) then
      call load_wide_number(r, v)
    else
      call with_memory(0, 1, 141, r, base_of(v, r), frame_place(v))
    end if
  end subroutine make_again

  ! The result of the last operation is still in the register from which it went to memory. Each instruction and each block adds to
  ! the text, so that its length tells whether this was the last one
  function is_at_hand(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = v == settled_value .and. a2_text%length == settled_length
  end function is_at_hand

  function fetch(v, spare, table) result(r)          ! the register of v. Without one it comes into the spare one
    integer, intent(in) :: v, spare
    type(name_table), intent(in) :: table
    integer :: r
    r = spare
    if (is_made_again(v)) then
      call make_again(v, r, table)
      return
    end if
    r = register_of(v)
    if (r >= 0) return
    r = spare
    if (slot_of(v) == 0) then
      call make_again(v, r, table)
    else if (is_at_hand(v)) then
      call copy(r, home(v), class_of(type_of(v)))
    else if (lanes_of(v) > 0) then
      call load_wide_slot(r, slot_of(v), lanes_of(v))
    else
      call load_slot(r, slot_of(v))
    end if
  end function fetch

  subroutine load_slot(r, s)
    integer, intent(in) :: r, s
    if (r >= 16) call with_memory(243, 0, 3966, r, r15, slot_place(s))         ! movq
    if (r < 16) call with_memory(0, 1, 139, r, r15, slot_place(s))
  end subroutine load_slot

  subroutine store_slot(r, s)
    integer, intent(in) :: r, s
    if (r >= 16) call with_memory(102, 0, 4054, r, r15, slot_place(s))
    if (r < 16) call with_memory(0, 1, 137, r, r15, slot_place(s))
  end subroutine store_slot

  ! A register of 16 bytes moves with instructions for 16 bytes. Those for 32 leave its upper half in use, and each older
  ! instruction of a procedure that is called then takes many cycles on processors of Intel

  subroutine load_wide_slot(r, s, lanes)               ! four slots, s is the last one with the lowest address
    integer, intent(in) :: r, s, lanes
    call find_slot(s)
    call wide_load(r, wide_bytes(lanes))
  end subroutine load_wide_slot

  subroutine store_wide_slot(r, s, lanes)
    integer, intent(in) :: r, s, lanes
    call find_slot(s)
    call wide_store(r, wide_bytes(lanes))
  end subroutine store_wide_slot

  function wide_bytes(lanes) result(bytes)          ! two lanes are numbers with 8 bytes, others fill the register
    integer, intent(in) :: lanes
    integer :: bytes
    bytes = 32
    if (lanes == 2) bytes = 16
  end function wide_bytes

  subroutine find_slot(s)
    integer, intent(in) :: s
    m_base = r15
    m_index = -1
    m_scale = 1
    m_distance = slot_place(s)
  end subroutine find_slot

  function home(v) result(r)                         ! where the result v comes, a spare one if it stands in memory
    integer, intent(in) :: v
    integer :: r
    r = register_of(v)
    if (r >= 0) return
    r = rax
    if (type_is_real(type_of(v)) .or. lanes_of(v) > 0) r = xmm0
  end function home

  subroutine settle(v)
    integer, intent(in) :: v
    if (register_of(v) >= 0) return
    if (slot_of(v) == 0) return
    if (lanes_of(v) > 0) call store_wide_slot(home(v), slot_of(v), lanes_of(v))
    if (lanes_of(v) == 0) call store_slot(home(v), slot_of(v))
    if (lanes_of(v) > 0) return
    settled_value = v
    settled_length = a2_text%length
  end subroutine settle

  subroutine wrap(type, r)                           ! 8 and 16 bits stand with their sign in 32
    integer, intent(in) :: type, r
    if (type == t_i8) call two(0, 0, 4030, r, r)
    if (type == t_i16) call two(0, 0, 4031, r, r)
    if (type == t_u8) call two(0, 0, 4022, r, r)
    if (type == t_u16) call two(0, 0, 4023, r, r)
  end subroutine wrap

  subroutine widen(type, to, from)                   ! to 64 bits, as parameters and results are given
    integer, intent(in) :: type, to, from
    if (type_bytes(type) == 8) then
      call copy(to, from, 2)
    else if (type_is_signed(type)) then
      call two(0, 1, 99, to, from)
    else
      call two(0, 0, 139, to, from)
    end if
  end subroutine widen

  ! ------ Operations

  subroutine write_value(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: code, r
    code = code_of(v)
    if (is_folded(v)) return
    if (lanes_of(v) > 0) then
      if (lanes_of(v) == 2) long_now = 0
      if (code >= o_add .and. code < o_convert .and. lanes_of(v)*type_bytes(type_of(v)) == 16) long_now = 0
      call write_wide(v, table)
      long_now = 1
      return
    end if
    select case (code)
    case (c_quiet)
      call line('c5 f8 77')                          ! vzeroupper
      return
    case (o_store)
      call write_store(v, table)
      return
    case (o_call, o_call_address)
      call write_call(v, table)
      return
    case (o_copy_memory)
      call write_copy(v, table)
      return
    case (o_clear_memory)
      call write_clear(v, table)
      return
    end select
    if (.not. needs_place(v)) return
    if (register_of(v) < 0 .and. slot_of(v) == 0) return       ! made at each use
    if (stays_given(v)) return
    select case (code)
    case (o_constant, o_address, o_procedure_address)
      call make_again(v, register_of(v), table)
    case (o_load)
      call write_load(v, table)
    case (o_convert)
      call write_convert(v, table)
    case (c_bits)
      r = spare_of((x_of(v)))
      if (lanes_of(x_of(v)) > 0) r = xmm0
      if (type_is_real(type_of(v)) .and. r == xmm0) r = home(v)
      r = fetch((x_of(v)), r, table)
      if (register_of(v) < 0 .and. type_is_real(type_of(v)) .and. r >= xmm0) then
        call store_slot(r, (slot_of(v)))
        return
      end if
      call copy(home(v), r, class_of(type_of(v)))
    case (c_select)
      call write_choice(v, table)
    case (c_rare)
      call write_rare(v, table)
    case (c_wide)
      call put_text(a2_text, 'call ')
      call put_name(a2_text, table, wide_name)
      call put_byte_to(a2_text, 10)
      call copy(home(v), rax, 1)
    case (c_wide_call)
      call copy(xmm0, fetch((x_of(v)), xmm0, table), class_of(type_of(v)))
      if (y_of(v) > 0) call copy(xmm1, fetch((y_of(v)), xmm1, table), class_of(type_of(v)))
      call put_text(a2_text, 'call ')
      call put_name(a2_text, table, (a_of(v)))
      call put_byte_to(a2_text, 10)
      call copy(home(v), xmm0, class_of(type_of(v)))
    case (c_lane)
      r = fetch((x_of(v)), xmm0, table)
      if (type_is_real(type_of(v))) then
        call wide_lane(home(v), r, int(n_of(v)))
      else if (n_of(v) == 0) then
        call copy(home(v), r, 2)
      else
        call wide_lane_bits(home(v), r)
      end if
    case (c_given)
      if (n_of(v) == 1) return                       ! write_arrival
      call copy(home(v), xmm0 + a_of(v), class_of(type_of(v)))
    case (c_second)
      call copy(home(v), xmm1, class_of(type_of(v)))
    case (c_reduce)
      call wide_reduce(home(v), fetch((x_of(v)), xmm0, table), int(n_of(v)), (type_of(v)), lanes_of(x_of(v)))
    case (c_fused)
      call write_fused_real(v, table)
    case (o_negate, o_square_root)
      call write_single(v, table)
    case (o_leading_zeros)
      call write_leading_zeros(v, table)
    case (o_multiply_high)
      r = fetch((y_of(v)), rcx, table)
      call copy(rax, fetch((x_of(v)), rax, table), 2)
      call two(0, 1, 247, 4, r)
      call copy(home(v), rdx, 2)
    case default
      if (code >= o_equal .and. code <= o_greater_equal) then
        call write_comparison(v, table)
      else if (type_is_real(type_of(v))) then
        call write_real(v, real_code(v), table)
      else
        call write_whole(v, table)
      end if
    end select
    call settle(v)
  end subroutine write_value

  subroutine write_wide(v, table)                    ! an operation with several lanes
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: code, x, y, z, d, bytes, lanes, spare
    code = code_of(v)
    lanes = lanes_of(v)
    bytes = type_bytes(type_of(v))
    if (code == o_store) then
      y = fetch((y_of(v)), xmm0, table)
      if (z_of(v) > 0) z = fetch((z_of(v)), scratch, table)
      call find_memory(v, table)
      if (z_of(v) > 0) call wide_store_some(y, z, bytes, lanes)
      if (z_of(v) == 0) call wide_store(y, lanes*bytes)
      return
    end if
    if (code == c_rare) then
      call write_rare(v, table)
      call settle(v)
      return
    end if
    d = home(v)
    if (code == o_load) then
      if (z_of(v) > 0) z = fetch((z_of(v)), scratch, table)
      call find_memory(v, table)
      if (z_of(v) > 0) call wide_load_some(d, z, bytes, lanes)
      if (z_of(v) == 0) call wide_load(d, lanes*bytes)
    else if (code == c_bits) then
      x = x_of(v)
      if (type_is_real(type_of(x)) .or. lanes_of(x) > 0) then
        call wide_copy(d, fetch(x, xmm0, table))
      else
        call wide_bits(d, fetch(x, rax, table))
      end if
    else if (is_wide_number(v)) then
      if (register_of(v) < 0) return                 ! read at each use
      call load_wide_number(d, v)
    else if (code == c_splat .and. is_folded(x_of(v))) then
      call find_memory((x_of(v)), table)
      call wide_splat(d, in_memory, bytes)
    else if (code == c_splat) then
      x = fetch((x_of(v)), spare_of((x_of(v))), table)
      call wide_splat(d, x, bytes)
    else if (code == c_pair .and. is_constant(x_of(v)) .and. is_constant(y_of(v))) then
      call load_pair(d, (x_of(v)), (y_of(v)))
    else if (code == c_numbers) then
      call load_four(d, (x_of(v)))
    else if (code == c_lane) then
      call wide_half(d, fetch((x_of(v)), xmm0, table), int(n_of(v)))
    else if (code == o_multiply .and. bytes == 8 .and. .not. type_is_real(type_of(v)) .and. n_of(v) == 2) then
      call fetch_two(v, x, y, table)
      call wide_multiply_short(d, x, y)
    else if (takes_slot(code, type_of(v))) then
      call fetch_two(v, x, y, table)
      call wide_operation(code, d, x, y, (type_of(v)))
    else
      if (code == c_fused) call put_slot_second(v)
      x = fetch((x_of(v)), xmm0, table)
      y = xmm1
      if (code == c_wide_call) then
        call wide_copy(xmm0, x)
        if (y_of(v) > 0) y = fetch((y_of(v)), xmm1, table)
        call wide_copy(xmm1, y)
        if (lanes == 2) call wide_twice(xmm0)        ! the form for four numbers, which gets no others that could take long
        if (lanes == 2 .and. y_of(v) > 0) call wide_twice(xmm1)
        call put_text(a2_text, 'call ')
        call put_name(a2_text, table, (a_of(v)))
        call put_byte_to(a2_text, 10)
        if (lanes == 2) call line('c5 f8 77')        ! vzeroupper
        call wide_copy(d, xmm0)
        call settle(v)
        return
      end if
      if (code == c_pair) then
        if (is_folded(y_of(v))) then
          call find_memory((y_of(v)), table)
          if (lanes == 2) call vex_operand(1, 1, 0, 0, 22, d, x)               ! vmovhpd
          if (lanes == 4) call wide_halves(d, x, in_memory)
          call settle(v)
          return
        end if
        y = fetch((y_of(v)), xmm1, table)
        if (n_of(v) > 0) then
          call wide_lanes_of_two(d, x, y, int(n_of(v)) - 1)
          call settle(v)
          return
        end if
        if (lanes == 2) call wide_pair(d, x, y)
        if (lanes == 4) call wide_halves(d, x, y)
        call settle(v)
        return
      end if
      if (y_of(v) > 0 .and. code /= c_fused) then
        if (is_folded(y_of(v))) y = fetch_or_place((y_of(v)), xmm1, table)
        if (.not. is_folded(y_of(v))) y = fetch((y_of(v)), xmm1, table)
      end if
      if (code == c_swap) then
        call wide_swap(d, x, int(n_of(v)))
      else if (code == c_fused) then
        spare = scratch
        if (d /= x .and. register_of(y_of(v)) /= d) spare = d  ! there the instruction needs no copy of it
        call fetch_factor_and_term(v, spare, y, z, table)
        call write_fused(d, x, y, z, int(n_of(v)), bytes, .true.)
      else if (code == c_select) then
        z = fetch((z_of(v)), scratch, table)
        call wide_select(d, x, y, z)
      else if (code == o_convert) then
        call wide_convert(d, x, (a_of(v)), (type_of(v)), lanes, int(n_of(v)))
      else if (code >= o_equal .and. code <= o_greater_equal) then
        call wide_compare(code, d, x, y, (a_of(v)))
      else if (code == o_shift_left .or. code == o_shift_right) then
        call wide_shift(code, d, x, (type_of(v)), int(n_of(v)))
      else if (code == o_multiply .and. bytes == 8 .and. .not. type_is_real(type_of(v))) then
        call wide_multiply_long(d, x, y)
      else
        call wide_operation(code, d, x, y, (type_of(v)))
      end if
    end if
    call settle(v)
  end subroutine write_wide

  function fetch_or_place(v, spare, table) result(r)           ! in_memory: a load within the operation, now the present place
    integer, intent(in) :: v, spare
    type(name_table), intent(in) :: table
    integer :: r
    if (is_folded(v) .and. code_of(v) == c_pair) then
      m_label = label_of_pair((x_of(v)), (y_of(v)))
      r = in_memory
    else if (is_folded(v) .and. code_of(v) == c_numbers) then
      m_label = label_of_four((x_of(v)))
      r = in_memory
    else if (is_folded(v)) then
      call find_memory(v, table)
      r = in_memory
    else if (stands_in_wide_slot(v) .and. is_wide_number(v)) then
      m_label = label_of_wide_number(v)
      r = in_memory
    else if (stands_in_wide_slot(v)) then
      m_base = r15
      m_index = -1
      m_distance = slot_place(slot_of(v))
      r = in_memory
    else
      r = fetch(v, spare, table)
    end if
  end function fetch_or_place

  function stands_in_wide_slot(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = lanes_of(v) > 0 .and. .not. is_made_again(v)
    if (answer) answer = register_of(v) < 0 .and. (slot_of(v) > 0 .or. is_wide_number(v))
  end function stands_in_wide_slot

  subroutine put_slot_second(v)                      ! of the factors, because the instruction can read this one there
    integer, intent(in) :: v
    integer :: x
    x = x_of(v)
    if (.not. stands_in_wide_slot(x) .or. is_folded(y_of(v)) .or. is_folded(z_of(v)) .or. n_of(v) == 3) return
    if (stands_in_wide_slot(y_of(v))) return
    x_of(v) = y_of(v)
    y_of(v) = x
  end subroutine put_slot_second

  function takes_slot(code, type) result(answer)     ! the second operand of this operation with lanes can stand in memory
    integer, intent(in) :: code, type
    logical :: answer
    answer = code == o_add .or. code == o_subtract
    if (type_is_real(type)) answer = answer .or. code == o_multiply .or. code == o_divide .or. code == o_xor .or. &
                                    code == o_smaller .or. code == o_larger
    if (.not. type_is_real(type)) answer = answer .or. code == o_and .or. code == o_or .or. code == o_xor
  end function takes_slot

  ! The operands of an operation with lanes, x in a register
  subroutine fetch_two(v, x, y, table)
    integer, intent(in) :: v
    integer, intent(out) :: x, y
    type(name_table), intent(in) :: table
    integer :: first, second
    first = x_of(v)
    second = y_of(v)
    if (is_commutative(code_of(v))) then
      if (stands_in_wide_slot(first) .and. .not. is_folded(second) .and. .not. stands_in_wide_slot(second)) then
        first = y_of(v)
        second = x_of(v)
      end if
    end if
    x = fetch(first, xmm0, table)
    y = fetch_or_place(second, xmm1, table)
  end subroutine fetch_two

  subroutine fetch_factor_and_term(v, spare, y, z, table)      ! of x*y + z. The one in memory last: the present place is its own
    integer, intent(in) :: v, spare
    integer, intent(out) :: y, z
    type(name_table), intent(in) :: table
    if (is_folded(y_of(v)) .or. stands_in_wide_slot(y_of(v)) .and. .not. is_folded(z_of(v))) then
      z = fetch((z_of(v)), spare, table)
      y = fetch_or_place((y_of(v)), xmm1, table)
    else
      y = fetch((y_of(v)), xmm1, table)
      z = fetch_or_place((z_of(v)), spare, table)
    end if
  end subroutine fetch_factor_and_term

  function spare_of(v) result(r)
    integer, intent(in) :: v
    integer :: r
    r = rax
    if (type_is_real(type_of(v))) r = xmm0
  end function spare_of

  subroutine find_memory(v, table)                   ! of a load or store. Spare: rcx and rdx
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: x, base, second, other
    integer(int64) :: distance
    x = x_of(v)
    distance = n_of(v)
    other = rdx
    if (index_of(v) > 0 .and. is_used(rdx)) then     ! rcx has to do
      other = rcx
      if (is_absent((index_of(v))) .and. is_absent(x)) then
        call add_up_address(v, table)
        return
      end if
    end if
    if (code_of(x) == o_local .or. code_of(x) == o_parameter) then
      base = base_of(x, rcx)
      distance = distance + frame_place(x)
    else
      base = fetch(x, rcx, table)
    end if
    second = -1
    if (index_of(v) > 0) second = fetch((index_of(v)), other, table)
    m_base = base
    m_index = second
    m_scale = scale_of(v)
    m_distance = distance
  end subroutine find_memory

  function is_absent(v) result(answer)               ! v comes into a register only for its use
    integer, intent(in) :: v
    logical :: answer
    if (code_of(v) == o_local .or. code_of(v) == o_parameter) then
      answer = code_of(v) == o_parameter .and. has_wide_slots
    else
      answer = is_made_again(v)
      if (.not. answer) answer = register_of(v) < 0
    end if
  end function is_absent

  subroutine add_up_address(v, table)                ! base and index in rcx. rdx has a value, which waits on the stack
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: x, r
    integer(int64) :: distance
    x = x_of(v)
    distance = n_of(v)
    r = fetch((index_of(v)), rcx, table)
    if (scale_of(v) > 1) call shift(1, 4, rcx, int(power_of(int(scale_of(v), int64)), int64))
    if (stands_in_slot(x)) then
      call with_memory(0, 1, 3, rcx, r15, slot_place(slot_of(x)))
    else
      call line('52')                                ! push rdx
      if (code_of(x) == o_parameter) then
        r = base_of(x, rdx)
        distance = distance + frame_place(x)
      else
        r = fetch(x, rdx, table)
      end if
      call two(0, 1, 3, rcx, rdx)
      call line('5a')                                ! pop rdx
    end if
    m_base = rcx
    m_index = -1
    m_scale = 1
    m_distance = distance
  end subroutine add_up_address

  subroutine load_from(type, r)                      ! the present place
    integer, intent(in) :: type, r
    select case (type)
    case (t_i8)
      call at_place(0, 0, 4030, r)
    case (t_u8)
      call at_place(0, 0, 4022, r)
    case (t_i16)
      call at_place(0, 0, 4031, r)
    case (t_u16)
      call at_place(0, 0, 4023, r)
    case (t_i32, t_u32)
      call at_place(0, 0, 139, r)
    case (t_f32)
      call at_place(243, 0, 3856, r)
    case (t_f64)
      call at_place(242, 0, 3856, r)
    case default
      call at_place(0, 1, 139, r)
    end select
  end subroutine load_from

  subroutine store_to(type, r)
    integer, intent(in) :: type, r
    select case (type)
    case (t_i8, t_u8)
      call at_place(0, 0, 136, r)
    case (t_i16, t_u16)
      call at_place(102, 0, 137, r)
    case (t_i32, t_u32)
      call at_place(0, 0, 137, r)
    case (t_f32)
      call at_place(243, 0, 3857, r)
    case (t_f64)
      call at_place(242, 0, 3857, r)
    case default
      call at_place(0, 1, 137, r)
    end select
  end subroutine store_to

  subroutine store_number(type, n)
    integer, intent(in) :: type
    integer(int64), intent(in) :: n
    integer :: prefix, code, bytes
    prefix = 0
    code = 199
    bytes = min(type_bytes(type), 4)
    if (bytes == 1) code = 198
    if (bytes == 2) prefix = 102
    call begin_code(prefix, wide_type(type), code, 0, m_index, m_base, .false.)
    call place_bytes(0)
    call number_bytes(n, bytes)
    call end_line()
  end subroutine store_number

  subroutine write_load(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    call find_memory(v, table)
    if (a_of(v) == 0) then
      call load_from((type_of(v)), home(v))
    else if (a_of(v) == t_i32) then                  ! with the widening behind it
      call at_place(0, 1, 99, home(v))
    else
      call load_from((a_of(v)), home(v))
    end if
  end subroutine write_load

  subroutine write_store(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: y, r
    y = y_of(v)
    if (code_of(y) == o_constant .and. (is_short(n_of(y)) .or. type_of(v) == t_f32) .and. &
        (type_bytes(type_of(v)) < 8 .or. .not. type_is_real(type_of(v)) .or. n_of(y) == 0)) then
      call find_memory(v, table)
      call store_number((type_of(v)), (n_of(y)))
      return
    end if
    r = fetch(y, spare_of(y), table)
    call find_memory(v, table)
    call store_to((type_of(v)), r)
  end subroutine write_store

  subroutine write_whole(v, table)                   ! an operation with two integers
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: code, type, wide, d, x, y
    logical :: has_number
    integer(int64) :: n
    code = code_of(v)
    type = type_of(v)
    wide = wide_type(type)
    d = home(v)
    y = y_of(v)
    has_number = .false.
    n = 0
    if (is_constant(y)) then
      n = n_of(y)
      has_number = is_short(n)
    end if
    select case (code)
    case (o_divide, o_remainder)
      call write_division(v, d, wide, table)
    case (o_shift_left, o_shift_right)
      if (has_number .and. (n < 0 .or. n >= 8*type_bytes(type))) has_number = .false.
      x = fetch((x_of(v)), rax, table)
      if (has_number) then
        call copy(d, x, 1 + wide)
        call shift(wide, shift_kind(code, type), d, n)
      else
        if (wide == 1 .or. code == o_shift_left) call copy(rax, x, 1 + wide)
        if (wide == 0 .and. code == o_shift_right) call widen(type, rax, x)
        x = fetch(y, rcx, table)
        call copy(rcx, x, 1)
        call two(0, 1, 211, shift_kind(code, type), rax)
        call copy(d, rax, 1 + wide)
      end if
      if (code == o_shift_left) call wrap(type, d)
    case (o_add, o_subtract, o_multiply, o_and, o_or, o_xor)
      x = fetch((x_of(v)), rax, table)
      if (has_number) then
        call with_constant(code, wide, d, x, n)
      else
        if (is_folded(y)) then
          call find_memory(y, table)
          y = d
          if (d /= x .and. (d == m_base .or. d == m_index)) y = rax
          call copy(y, x, 1 + wide)
          call at_place(0, wide, byte_of(code), y)
          call copy(d, y, 1 + wide)
        else if (stands_in_slot(y)) then
          call copy(d, x, 1 + wide)
          call with_memory(0, wide, byte_of(code), d, r15, slot_place(slot_of(y)))
        else
          y = fetch(y, rcx, table)
          call with_register(code, wide, d, x, y)
        end if
      end if
      if (code == o_add .or. code == o_subtract .or. code == o_multiply) call wrap(type, d)
    case default
      stop 1                                         ! no instruction for this operation
    end select
  end subroutine write_whole

  function shift_kind(code, type) result(extension)
    integer, intent(in) :: code, type
    integer :: extension
    extension = 4
    if (code == o_shift_right) extension = 5
    if (code == o_shift_right .and. type_is_signed(type)) extension = 7
  end function shift_kind

  subroutine shift(wide, extension, r, n)
    integer, intent(in) :: wide, extension, r
    integer(int64), intent(in) :: n
    if (n == 0) return
    call begin_code(0, wide, 193, 0, -1, r, .false.)
    call byte(192 + 8*extension + iand(r, 7))
    call number_bytes(n, 1)
    call end_line()
  end subroutine shift

  function byte_of(code) result(b)                   ! of the instruction with two registers
    integer, intent(in) :: code
    integer :: b
    b = 3
    if (code == o_subtract) b = 43
    if (code == o_and) b = 35
    if (code == o_or) b = 11
    if (code == o_xor) b = 51
    if (code == o_multiply) b = 4015
  end function byte_of

  subroutine with_register(code, wide, d, x, y)
    integer, intent(in) :: code, wide, d, x, y
    if (d == x) then
      call two(0, wide, byte_of(code), d, y)
    else if (d == y .and. code == o_subtract) then
      call two(0, wide, 247, 3, d)                   ! neg, add
      call two(0, wide, 3, d, x)
    else if (d == y) then
      call two(0, wide, byte_of(code), d, x)
    else if (code == o_add) then
      m_base = x
      m_index = y
      m_scale = 1
      m_distance = 0
      call at_place(0, wide, 141, d)
    else
      call copy(d, x, 1 + wide)
      call two(0, wide, byte_of(code), d, y)
    end if
  end subroutine with_register

  subroutine with_constant(code, wide, d, x, n)
    integer, intent(in) :: code, wide, d, x
    integer(int64), intent(in) :: n
    integer :: power
    select case (code)
    case (o_add)
      if (d == x) call with_number(0, wide, 0, d, n)
      if (d == x .and. n == -1) then
        flags_register = d
        flags_wide = wide
        flags_length = a2_text%length
      end if
      if (d /= x) call with_memory(0, wide, 141, d, x, n)
    case (o_subtract)
      call copy(d, x, 1 + wide)
      call with_number(0, wide, 5, d, n)
    case (o_multiply)
      power = power_of(n)
      if (n == 3 .or. n == 5 .or. n == 9) then
        m_base = x
        m_index = x
        m_scale = int(n - 1)
        m_distance = 0
        call at_place(0, wide, 141, d)
      else if (power >= 0) then
        call copy(d, x, 1 + wide)
        call shift(wide, 4, d, int(power, int64))
      else
        call begin_code(0, wide, 105, d, -1, x, .false.)
        call byte(192 + 8*iand(d, 7) + iand(x, 7))
        call number_bytes(n, 4)
        call end_line()
      end if
    case (o_and)
      call copy(d, x, 1 + wide)
      if (n >= 0) call with_number(0, 0, 4, d, n)
      if (n < 0) call with_number(0, wide, 4, d, n)
    case (o_or)
      call copy(d, x, 1 + wide)
      call with_number(0, wide, 1, d, n)
    case default
      call copy(d, x, 1 + wide)
      call with_number(0, wide, 6, d, n)
    end select
  end subroutine with_constant

  subroutine write_division(v, d, wide, table)
    integer, intent(in) :: v, d, wide
    type(name_table), intent(in) :: table
    integer :: x, y, extension
    y = fetch((y_of(v)), rcx, table)
    x = fetch((x_of(v)), rax, table)
    call copy(rax, x, 1 + wide)
    extension = 6
    if (wide == 1) then                              ! two numbers below 2**32 take a third of the time
      call line('48 89 c2')
      call two(0, 1, 11, rdx, y)
      call line('48 c1 ea 20')                       ! now 0
      if (y >= 8) call line('75 05')
      if (y < 8) call line('75 04')
      call two(0, 0, 247, 6, y)
      if (type_is_signed(type_of(v))) call line('eb 12')
      if (.not. type_is_signed(type_of(v))) call line('eb 05')
    end if
    if (type_is_signed(type_of(v))) then
      extension = 7
      call with_number(0, wide, 7, y, -1_int64)      ! the smallest number has no positive one, and the processor would stop there
      if (wide == 1) then
        call line('75 07')
        call line('48 f7 d8')                        ! negate rax
        call line('31 d2')
        call line('eb 05')
        call line('48 99')                           ! the sign into rdx
      else
        call line('75 06')
        call line('f7 d8')
        call line('31 d2')
        if (y >= 8) call line('eb 04')
        if (y < 8) call line('eb 03')
        call line('99')
      end if
    else
      call two(0, 0, 49, rdx, rdx)
    end if
    call two(0, wide, 247, extension, y)
    if (code_of(v) == o_divide) call copy(d, rax, 1 + wide)
    if (code_of(v) == o_remainder) call copy(d, rdx, 1 + wide)
    call wrap((type_of(v)), d)
  end subroutine write_division

  subroutine write_single(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: type, d, x
    integer(int64) :: n
    type = type_of(v)
    d = home(v)
    x = fetch((x_of(v)), spare_of((x_of(v))), table)
    if (code_of(v) == o_square_root) then
      call set_first(d, x)                           ! otherwise it would wait for the old value of d
      call two(letter(type), 0, 3921, d, x)
    else if (type_is_real(type) .and. is_wide_now) then          ! the sign bit changes
      n = ishft(1_int64, 8*type_bytes(type) - 1)
      m_label = label_of_lanes(n, type_bytes(type))
      call vex_operand(1, 0, 0, 0, 87, d, x)
    else if (type_is_real(type)) then
      if (type == t_f32) call set_number(rax, 2147483648_int64, 0)
      if (type /= t_f32) call set_number(rax, ishft(1_int64, 63), 1)
      call copy(xmm1, rax, class_of(type))
      call copy(d, x, class_of(type))
      call two(0, 0, 3927, d, xmm1)
    else
      call copy(d, x, class_of(type))
      call two(0, wide_type(type), 247, 3, d)
      call wrap(type, d)
    end if
  end subroutine write_single

  subroutine write_leading_zeros(v, table)           ! of 64 bits
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: d, x
    d = home(v)
    x = fetch((x_of(v)), rax, table)
    if (has_avx2) then                               ! each of these processors has lzcnt
      call two(243, 1, 4029, d, x)
      return
    end if
    call two(0, 1, 4029, d, x)                       ! bsr: the place of the highest bit, if there is one
    call set_number(rcx, 127_int64, 0)
    call two(0, 1, 3908, d, rcx)                     ! cmovz
    call with_number(0, 1, 6, d, 63_int64)
  end subroutine write_leading_zeros

  function real_code(v) result(code)
    integer, intent(in) :: v
    integer :: code
    code = 3928                                      ! 0f 58: add
    if (code_of(v) == o_multiply) code = 3929
    if (code_of(v) == o_subtract) code = 3932
    if (code_of(v) == o_divide) code = 3934
    if (code_of(v) == o_smaller) code = 3933         ! minss, minsd. They give the second operand if one is NaN
    if (code_of(v) == o_larger) code = 3935
  end function real_code

  subroutine write_real(v, code, table)
    integer, intent(in) :: v, code
    type(name_table), intent(in) :: table
    integer :: prefix, d, x, y
    prefix = letter((type_of(v)))
    d = home(v)
    x = x_of(v)
    y = y_of(v)
    if (is_folded(y)) then
      x = fetch(x, xmm0, table)
      call find_memory(y, table)
      call set_first(d, x)
      call at_place(prefix, 0, code, d)
      return
    end if
    if (code_of(v) == o_add .or. code_of(v) == o_multiply) then
      if (stands_in_memory(x) .and. .not. stands_in_memory(y) .or. is_at_hand(y)) then       ! it reads its second operand there
        x = y
        y = x_of(v)
      end if
    end if
    x = fetch(x, xmm0, table)
    if (is_in_table(y)) then
      call set_first(d, x)
      call with_real_constant(prefix, code, d, y)
      return
    end if
    if (stands_in_memory(y)) then
      call find_slot((slot_of(y)))
      call set_first(d, x)
      call at_place(prefix, 0, code, d)
      return
    end if
    y = fetch(y, xmm1, table)
    if (is_wide_now) then
      second_now = x
      call two(prefix, 0, code, d, y)
    else if (d == y .and. d /= x) then
      if (code_of(v) == o_add .or. code_of(v) == o_multiply) then
        call two(prefix, 0, code, d, x)
      else
        call copy(xmm0, x, 3)
        call two(prefix, 0, code, xmm0, y)
        call copy(d, xmm0, 3)
      end if
    else
      call copy(d, x, 3)
      call two(prefix, 0, code, d, y)
    end if
  end subroutine write_real

  subroutine set_first(d, x)                         ! x is the first operand of the next operation, whose result comes to d
    integer, intent(in) :: d, x
    if (is_wide_now) second_now = x
    if (.not. is_wide_now) call copy(d, x, 3)
  end subroutine set_first

  subroutine write_fused_real(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: x, y, z, d, spare
    d = home(v)
    if (is_folded(y_of(v)) .or. is_folded(z_of(v))) then
      x = fetch((x_of(v)), xmm0, table)
      spare = xmm0
      if (x == xmm0) spare = xmm1
      if (d /= x .and. is_folded(y_of(v))) spare = d
      call fetch_factor_and_term(v, spare, y, z, table)
      call write_fused(d, x, y, z, int(n_of(v)), type_bytes(type_of(v)), .false.)
      return
    end if
    x = x_of(v)
    y = y_of(v)
    if (stands_in_memory(x) .and. .not. stands_in_memory(y)) then
      x = y_of(v)
      y = x_of(v)
    end if
    z = z_of(v)
    spare = xmm0                                     ! an operand without a register comes to the place of the result
    if (stands_in_memory(y)) then
      if (.not. has_register(x) .and. d /= register_or_none(z)) then
        x = fetch(x, d, table)
      else
        x = fetch(x, xmm1, table)
      end if
      if (d /= x) spare = d
      if (x == xmm0) spare = xmm1
      z = fetch(z, spare, table)
      call take_place(y)
      y = in_memory
    else if (stands_in_memory(z)) then
      if (.not. has_register(x) .and. d /= register_or_none(y)) then
        x = fetch(x, d, table)
      else
        x = fetch(x, xmm1, table)
      end if
      if (x == xmm0) spare = xmm1
      y = fetch(y, spare, table)
      call take_place(z)
      z = in_memory
    else
      x = fetch(x, xmm0, table)
      y = fetch(y, xmm1, table)
      if (d /= x .and. d /= y) spare = d
      if (spare == x) spare = xmm1
      z = fetch(z, spare, table)
    end if
    call write_fused(d, x, y, z, int(n_of(v)), type_bytes(type_of(v)), .false.)
  end subroutine write_fused_real

  function stands_in_memory(v) result(answer)        ! only there, as a constant or in a slot
    integer, intent(in) :: v
    logical :: answer
    answer = is_in_table(v)
    if (answer .or. is_made_again(v) .or. is_at_hand(v)) return
    if (.not. has_register(v)) answer = slot_of(v) > 0
  end function stands_in_memory

  subroutine take_place(v)                           ! the next instruction reads v there
    integer, intent(in) :: v
    if (is_in_table(v)) then
      m_label = label_of_number(v)
    else
      call find_slot((slot_of(v)))
    end if
  end subroutine take_place

  function register_or_none(v) result(r)
    integer, intent(in) :: v
    integer :: r
    r = -1
    if (is_made_again(v)) return
    r = register_of(v)
  end function register_or_none

  ! ------ Comparisons

  subroutine write_flags(v, condition, table)        ! condition: as in the instructions that depend on it
    integer, intent(in) :: v
    integer, intent(out) :: condition
    type(name_table), intent(in) :: table
    integer :: code, type, x, y
    integer(int64) :: n
    logical :: has_number
    code = code_of(v)
    type = a_of(v)
    x = x_of(v)
    y = y_of(v)
    if (type_is_real(type)) then
      if (code == o_less .or. code == o_less_equal) call compare_reals(type, 3887, y, x, table)
      if (code == o_greater .or. code == o_greater_equal) call compare_reals(type, 3887, x, y, table)
      if (code == o_equal .or. code == o_not_equal) call compare_reals(type, 3886, x, y, table)
      condition = 7
      if (code == o_less_equal .or. code == o_greater_equal) condition = 3
      if (code == o_equal) condition = 4
      if (code == o_not_equal) condition = 5
      return
    end if
    n = 0
    has_number = .false.
    if (is_constant(y)) then
      n = n_of(y)
      has_number = is_short(n)
    end if
    x = fetch(x, rax, table)
    if (has_number .and. n == 0) then                ! a round less: the smallest integer does not come here
      if (x /= flags_register .or. wide_type(type) /= flags_wide .or. a2_text%length /= flags_length .or. &
          type == t_u32 .or. type == t_u64) call two(0, wide_type(type), 133, x, x)
    else if (has_number) then
      call with_number(0, wide_type(type), 7, x, n)
    else if (stands_in_slot(y)) then
      call with_memory(0, wide_type(type), 59, x, r15, slot_place(slot_of(y)))
    else
      y = fetch(y, rcx, table)
      call two(0, wide_type(type), 59, x, y)
    end if
    select case (code)
    case (o_equal)
      condition = 4
    case (o_not_equal)
      condition = 5
    case (o_less)
      condition = 12
    case (o_less_equal)
      condition = 14
    case (o_greater)
      condition = 15
    case default
      condition = 13
    end select
    if (type == t_u32 .or. type == t_u64) then
      if (code == o_less) condition = 2
      if (code == o_less_equal) condition = 6
      if (code == o_greater) condition = 7
      if (code == o_greater_equal) condition = 3
    end if
  end subroutine write_flags

  subroutine compare_reals(type, code, x, y, table)  ! comiss reports every NaN as invalid, ucomiss does not
    integer, intent(in) :: type, code, x, y
    type(name_table), intent(in) :: table
    integer :: prefix, first
    prefix = 0
    if (type /= t_f32) prefix = 102
    first = fetch(x, xmm0, table)
    if (is_in_table(y)) then
      call with_real_constant(prefix, code, first, y)
    else
      call two(prefix, 0, code, first, fetch(y, xmm1, table))
    end if
  end subroutine compare_reals

  subroutine write_comparison(v, table)              ! 1 or 0
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: condition, d
    call write_flags(v, condition, table)
    d = home(v)
    call set_from_condition(condition)
    if (type_is_real((a_of(v))) .and. code_of(v) == o_equal) call line('0f 9b c1 20 c8')           ! setnp cl. and al, cl
    if (type_is_real((a_of(v))) .and. code_of(v) == o_not_equal) call line('0f 9a c1 08 c8')       ! setp cl. or al, cl
    call two(0, 0, 4022, d, rax)
  end subroutine write_comparison

  subroutine set_from_condition(condition)           ! setcc al
    integer, intent(in) :: condition
    call byte(15)
    call byte(144 + condition)
    call byte(192)
    call end_line()
  end subroutine set_from_condition

  subroutine write_choice(v, table)                  ! nothing behind the comparison changes its flags
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: condition, d, x, y, z, wide
    z = z_of(v)
    if (is_folded(z)) then
      call write_flags(z, condition, table)
    else
      x = fetch(z, rax, table)
      call two(0, 0, 133, x, x)
      condition = 5
    end if
    wide = wide_type(type_of(v))
    d = home(v)
    x = x_of(v)
    y = y_of(v)
    if (is_truth_of_choice(v)) then
      if (n_of(x) == 0) condition = ieor(condition, 1)
      call set_from_condition(condition)
      call two(0, 0, 4022, d, rax)
    else if (place_or_none(x) == d) then
      call fetch_quietly(y, rcx, z, table)
      call two(0, wide, 3904 + ieor(condition, 1), d, z)
    else
      call fetch_quietly(y, d, z, table)
      call copy(d, z, 1 + wide)
      call fetch_quietly(x, rcx, z, table)
      call two(0, wide, 3904 + condition, d, z)
    end if
  end subroutine write_choice

  ! The value x, also with lanes. Behind the procedure stands the call for the rare case: xmm0 and xmm1 get the argument and x, eax
  ! one bit for each number that needs the function. The result comes in xmm0, and nothing else changes
  subroutine write_rare(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: condition, d, z, bits, rare, back
    labels = labels + 2
    rare = labels - 1
    back = labels
    z = z_of(v)
    condition = 5
    bits = 1
    if (lanes_of(v) > 0) then
      bits = ishft(1, lanes_of(v)) - 1
      call wide_signs(rax, fetch(z, scratch, table), type_bytes(type_of(v)), lanes_of(v))
      if (n_of(v) == 0) call two(0, 0, 133, rax, rax)
      if (n_of(v) == 1) call with_number(0, 0, 7, rax, int(bits, int64))
    else if (is_folded(z)) then
      call write_flags(z, condition, table)
    else
      z = fetch(z, rax, table)
      call two(0, 0, 133, z, z)
    end if
    if (lanes_of(v) == 0 .and. n_of(v) == 1) condition = ieor(condition, 1)
    call byte(15)
    call byte(128 + condition)
    call put_label('>', rare)
    d = home(v)
    call open_aside()
    call put_label(':', rare)
    call copy_all(xmm0, fetch((y_of(v)), xmm0, table), lanes_of(v))
    call copy_all(xmm1, fetch((x_of(v)), xmm1, table), lanes_of(v))
    if (lanes_of(v) == 0) call set_number(rax, 1_int64, 0)
    if (lanes_of(v) > 0 .and. n_of(v) == 1) call with_number(0, 0, 6, rax, int(bits, int64))
    call put_text(a2_text, 'call ')
    call put_name(a2_text, table, (a_of(v)))
    call put_byte_to(a2_text, 10)
    call copy_all(d, xmm0, lanes_of(v))
    call put_label('jump ', back)
    call close_aside()
    call copy_all(d, fetch((x_of(v)), d, table), lanes_of(v))
    call put_label(':', back)
  end subroutine write_rare

  subroutine copy_all(to, from, lanes)
    integer, intent(in) :: to, from, lanes
    if (lanes > 0) call wide_copy(to, from)
    if (lanes == 0) call copy(to, from, 4)
  end subroutine copy_all

  subroutine fetch_quietly(v, spare, r, table)       ! without any change of the flags
    integer, intent(in) :: v, spare
    integer, intent(out) :: r
    type(name_table), intent(in) :: table
    if (code_of(v) == o_constant .and. place_or_none(v) < 0) then
      if (n_of(v) == 0) then
        r = spare
        call begin_code(0, 0, 184 + iand(r, 7), 0, -1, r, .false.)
        call number_bytes(0_int64, 4)
        call end_line()
        return
      end if
    end if
    r = fetch(v, spare, table)
  end subroutine fetch_quietly

  ! ------ Conversions

  subroutine write_convert(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: from, to, d, x
    from = a_of(v)
    to = type_of(v)
    d = home(v)
    x = fetch((x_of(v)), spare_of((x_of(v))), table)
    if (type_is_real(from) .and. type_is_real(to)) then
      call set_first(d, x)
      call two(letter(from), 0, 3930, d, x)
    else if (type_is_real(to)) then
      call whole_to_real(from, to, d, x)
    else if (type_is_real(from)) then
      call real_to_whole(from, to, d, x)
    else if (type_bytes(to) == 8) then
      call widen(from, d, x)
    else
      call copy(d, x, 1)
      call wrap(to, d)
    end if
  end subroutine write_convert

  subroutine whole_to_real(from, to, d, x)
    integer, intent(in) :: from, to, d, x
    integer :: over
    if (from == t_u64) then                          ! halves of numbers from 2**63, rounded to odd
      labels = labels + 2
      over = labels
      call copy(rax, x, 2)
      call two(0, 0, 3927, d, d)
      call line('48 85 c0')                          ! test rax, rax. jns
      call put_label('0f 89 >', over - 1)
      call line('48 89 c1 83 e1 01 48 d1 e8 48 09 c8')         ! mov rcx, rax. and ecx, 1. shr rax, 1. or rax, rcx
      call two(letter(to), 1, 3882, d, rax)
      call two(letter(to), 0, 3928, d, d)
      call put_label('jump ', over)
      call put_label(':', over - 1)
      call two(letter(to), 1, 3882, d, rax)
      call put_label(':', over)
      return
    end if
    if (from == t_u32) call copy(rax, x, 1)
    call two(0, 0, 3927, d, d)                       ! the instruction would wait for the old value
    if (from == t_u32) then
      call two(letter(to), 1, 3882, d, rax)
    else
      call two(letter(to), wide_type(from), 3882, d, x)
    end if
  end subroutine whole_to_real

  subroutine real_to_whole(from, to, d, x)
    integer, intent(in) :: from, to, d, x
    integer :: over
    call two(letter(from), 1, 3884, d, x)
    if (to == t_u64) then
      labels = labels + 1
      over = labels
      call two(0, 1, 133, d, d)                      ! the result is negative if the number was too large
      call put_label('0f 89 >', over)
      call set_number(rcx, 4890909195324358656_int64, 1)       ! 2.0**63
      call copy(xmm1, rcx, 4)
      if (from == t_f32) call two(242, 0, 3930, xmm1, xmm1)
      call copy(xmm0, x, 4)
      call two(letter(from), 0, 3932, xmm0, xmm1)
      call two(letter(from), 1, 3884, d, xmm0)
      call begin_code(0, 1, 4026, 0, -1, d, .false.)           ! btc d, 63
      call byte(192 + 56 + iand(d, 7))
      call byte(63)
      call end_line()
      call put_label(':', over)
    end if
    call wrap(to, d)
  end subroutine real_to_whole

  ! ------ Calls and memory

  subroutine write_call(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: r, d
    call give_arguments(v, table)
    if (code_of(v) == o_call_address) then
      call two(0, 0, 255, 2, rcx)
    else
      call put_text(a2_text, 'call ')
      call put_name(a2_text, table, a_of(v))
      call end_line()
    end if
    if (type_of(v) == t_none) return
    r = r8
    if (type_is_real(type_of(v))) r = xmm0
    d = register_of(v)
    if (d >= 0) call copy(d, r, class_of(type_of(v)))
    if (slot_of(v) > 0) call store_slot(r, slot_of(v))
  end subroutine write_call

  ! The last operand is the first argument. An address that is called comes into rcx
  subroutine give_arguments(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: k, x, r
    do k = register_arguments, y_of(v) - 1
      call give_in_memory((argument(v, k)), 8_int64*k, table)
    end do
    call open_moves()
    do k = 0, min(y_of(v), register_arguments) - 1
      x = argument(v, k)
      if (code_of(x) == o_constant .or. is_real_register(x)) cycle
      call add_place_move(argument_register(k), source_of(x), x, 2)
    end do
    if (code_of(v) == o_call_address) call add_place_move(rcx, source_of(z_of(v)), (z_of(v)), 2)
    call write_moves(table)
    do k = 0, min(y_of(v), register_arguments) - 1
      x = argument(v, k)
      r = argument_register(k)
      if (code_of(x) == o_constant) then
        call set_number(r, given_bits(x), 1)
      else if (is_real_register(x)) then
        call copy(r, register_of(x), class_of(type_of(x)))
      else if (type_bytes(type_of(x)) < 8 .and. .not. type_is_real(type_of(x))) then
        call widen(type_of(x), r, r)
      end if
    end do
  end subroutine give_arguments

  function is_real_register(x) result(answer)
    integer, intent(in) :: x
    logical :: answer
    answer = type_is_real(type_of(x)) .and. register_of(x) >= 0
  end function is_real_register

  subroutine give_in_memory(x, place, table)
    integer, intent(in) :: x
    integer(int64), intent(in) :: place
    type(name_table), intent(in) :: table
    integer :: r
    if (code_of(x) == o_constant) then
      call set_number(rax, given_bits(x), 1)
      r = rax
    else
      r = fetch(x, spare_of(x), table)
      if (type_bytes(type_of(x)) < 8 .and. .not. type_is_real(type_of(x))) then
        call widen(type_of(x), rax, r)
        r = rax
      end if
    end if
    if (r >= 16) call with_memory(102, 0, 4054, r, rsp, place)           ! movq
    if (r < 16) call with_memory(0, 1, 137, r, rsp, place)
  end subroutine give_in_memory

  subroutine write_copy(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: to, from, count
    logical :: is_wide
    if (is_constant(z_of(v))) then
      if (n_of(z_of(v)) <= 128) then
        call copy_short(v, table)
        return
      end if
    end if
    count = fetch((z_of(v)), rcx, table)
    call copy(rcx, count, 2)
    to = fetch((x_of(v)), rax, table)
    from = fetch((y_of(v)), rdx, table)
    if (from == rdi) then
      call copy(rdx, from, 2)
      from = rdx
    end if
    call copy(rdi, to, 2)
    call copy(rsi, from, 2)
    is_wide = can_be_wide((z_of(v)))
    if (is_wide) then
      call open_wide('5a', '51', table)
      call line('48 8b d6 48 2b d7 48 83 fa 40 72 1a')         ! rdx = rsi - rdi. If it is from 0 to 63, the start
      call line('c5 fe 6f 06 c5 fe 7f 07 48 8b d7 48 f7 da')   ! below would change what the loop reads
      call line('83 e2 1f 48 03 fa 48 03 f2 48 2b ca')         ! 32 bytes, then on from the next multiple of 32 in rdi
      call line('48 83 e9 40')                       ! sub rcx, 64
      call line('c5 fe 6f 06 c5 fe 6f 4e 20 48 83 c6 40')      ! vmovdqu ymm0, [rsi]. ymm1, [rsi+32]. add rsi, 64
      call line('c5 fe 7f 07 c5 fe 7f 4f 20 48 83 c7 40')
      call line('48 83 e9 40 73 e0')                 ! sub rcx, 64. jae to the loop
      call line('c5 f8 77 48 83 c1 40')              ! vzeroupper. add rcx, 64
    end if
    if (is_wide) call copy_loop(0)                   ! the aligned start leaves any number
    if (.not. is_wide) call copy_loop(known_zeros((z_of(v))))
  end subroutine write_copy

  ! rcx bytes: from 256 on, 64 at once if the processor has AVX2. What is left is for the loop behind. behind, rest: to there
  subroutine open_wide(behind, rest, table)
    character(len=*), intent(in) :: behind, rest
    type(name_table), intent(in) :: table
    call put_text(a2_text, '48 81 f9 00 01 00 00 72 ')
    if (has_avx2) then                               ! no question, so the jump is as short as the one behind it
      call line(rest)
      return
    end if
    call line(behind)                                ! cmp rcx, 256. jb
    call put_text(a2_text, 'call ')
    call put_name(a2_text, table, wide_name)
    call put_byte_to(a2_text, 10)
    call put_text(a2_text, '3c 02 75 ')
    call line(rest)                                  ! cmp al, 2. jne
  end subroutine open_wide

  function can_be_wide(count) result(answer)
    integer, intent(in) :: count
    logical :: answer
    answer = wide_name /= 0
    if (answer .and. is_constant(count)) answer = n_of(count) >= 256
  end function can_be_wide

  ! rcx bytes from rsi to rdi, lowest first. rep movsb is many times slower on some processors, depending on the two addresses
  subroutine copy_loop(zeros)
    integer, intent(in) :: zeros                     ! the count is a multiple of 2**zeros
    call line('48 83 e9 20 72 1c')                   ! sub rcx, 32. jb behind the loop
    call line('0f 10 06 0f 10 4e 10 48 83 c6 20')    ! movups xmm0, [rsi]. movups xmm1, [rsi+16]. add rsi, 32
    call line('0f 11 07 0f 11 4f 10 48 83 c7 20')    ! movups [rdi], xmm0. movups [rdi+16], xmm1. add rdi, 32
    call line('48 83 e9 20 73 e4')                   ! sub rcx, 32. jae to the loop
    if (zeros < 5) call line('f6 c1 10 74 0e 0f 10 06 48 83 c6 10 0f 11 07 48 83 c7 10')     ! test cl, 16. je. 16 bytes
    if (zeros < 4) call line('f6 c1 08 74 0e 48 8b 16 48 83 c6 08 48 89 17 48 83 c7 08')
    if (zeros < 3) call line('f6 c1 04 74 0c 8b 16 48 83 c6 04 89 17 48 83 c7 04')
    if (zeros < 2) call line('f6 c1 02 74 0e 0f b7 16 48 83 c6 02 66 89 17 48 83 c7 02')
    if (zeros < 1) call line('f6 c1 01 74 05 0f b6 16 88 17')
  end subroutine copy_loop

  subroutine clear_loop(zeros)                       ! rcx bytes from rdi on
    integer, intent(in) :: zeros
    call line('0f 57 c0 48 83 e9 20 72 11')          ! xorps xmm0, xmm0. sub rcx, 32. jb behind the loop
    call line('0f 11 07 0f 11 47 10 48 83 c7 20 48 83 e9 20 73 ef')
    if (zeros < 5) call line('f6 c1 10 74 07 0f 11 07 48 83 c7 10')
    if (zeros < 4) call line('f6 c1 08 74 08 66 0f d6 07 48 83 c7 08')
    if (zeros < 3) call line('f6 c1 04 74 08 66 0f 7e 07 48 83 c7 04')
    if (zeros < 2) call line('f6 c1 02 74 09 66 c7 07 00 00 48 83 c7 02')
    if (zeros < 1) call line('f6 c1 01 74 03 c6 07 00')
  end subroutine clear_loop

  subroutine copy_short(v, table)                    ! 16 bytes with one instruction, then the rest
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: to, from, step
    integer(int64) :: at, bytes
    bytes = n_of(z_of(v))
    if (bytes <= 0) return
    to = fetch((x_of(v)), rax, table)
    from = fetch((y_of(v)), rcx, table)
    at = 0
    do while (at < bytes)
      step = 1
      if (bytes - at >= 2) step = 2
      if (bytes - at >= 4) step = 4
      if (bytes - at >= 8) step = 8
      if (bytes - at >= 16) step = 16
      select case (step)
      case (16)
        call with_memory(0, 0, 3856, xmm0, from, at)
        call with_memory(0, 0, 3857, xmm0, to, at)
      case (8)
        call with_memory(0, 1, 139, rdx, from, at)
        call with_memory(0, 1, 137, rdx, to, at)
      case (4)
        call with_memory(0, 0, 139, rdx, from, at)
        call with_memory(0, 0, 137, rdx, to, at)
      case (2)
        call with_memory(0, 0, 4023, rdx, from, at)
        call with_memory(102, 0, 137, rdx, to, at)
      case default
        call with_memory(0, 0, 4022, rdx, from, at)
        call with_memory(0, 0, 136, rdx, to, at)
      end select
      at = at + step
    end do
  end subroutine copy_short

  subroutine write_clear(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: to, count
    integer(int64) :: at, bytes
    logical :: is_wide
    if (is_constant(y_of(v))) then
      if (n_of(y_of(v)) <= 128) then
        bytes = n_of(y_of(v))
        if (bytes <= 0) return
        to = fetch((x_of(v)), rax, table)
        m_base = to
        m_index = -1
        m_scale = 1
        at = 0
        if (bytes >= 16) call two(0, 0, 3927, xmm0, xmm0)
        do while (at < bytes)
          m_distance = at
          if (bytes - at >= 16) then
            call at_place(0, 0, 3857, xmm0)
            at = at + 16
          else if (bytes - at >= 8) then
            call store_number(t_i64, 0_int64)
            at = at + 8
          else if (bytes - at >= 4) then
            call store_number(t_i32, 0_int64)
            at = at + 4
          else
            call store_number(t_i8, 0_int64)
            at = at + 1
          end if
        end do
        return
      end if
    end if
    count = fetch((y_of(v)), rcx, table)
    call copy(rcx, count, 2)
    to = fetch((x_of(v)), rax, table)
    call copy(rdi, to, 2)
    is_wide = can_be_wide((y_of(v)))
    if (is_wide) then
      call open_wide('3e', '35', table)
      call line('c5 f9 ef c0 c5 fe 7f 07 48 8b d7 48 f7 da')   ! vpxor xmm0, xmm0. 32 bytes, then on from the next
      call line('83 e2 1f 48 03 fa 48 2b ca')        ! multiple of 32 in rdi
      call line('48 83 e9 40')                       ! sub rcx, 64
      call line('c5 fe 7f 07 c5 fe 7f 47 20 48 83 c7 40')      ! vmovdqu [rdi], ymm0. [rdi+32], ymm0. add rdi, 64
      call line('48 83 e9 40 73 ed')                 ! sub rcx, 64. jae to the loop
      call line('c5 f8 77 48 83 c1 40')              ! vzeroupper. add rcx, 64
    end if
    if (is_wide) call clear_loop(0)
    if (.not. is_wide) call clear_loop(known_zeros((y_of(v))))
  end subroutine write_clear

  ! ------ Ends of blocks

  subroutine jump_to(b)
    integer, intent(in) :: b
    call put_label('jump ', block_labels + goal(b))
  end subroutine jump_to

  subroutine jump_on(condition, b)
    integer, intent(in) :: condition, b
    call byte(15)
    call byte(128 + condition)
    call put_label('>', block_labels + goal(b))
  end subroutine jump_on

  subroutine write_end(b, next, table)
    integer, intent(in) :: b, next
    type(name_table), intent(in) :: table
    integer :: v, r, condition, first, second
    logical :: is_ordered
    v = end_value(b)
    select case (end_kind(b))
    case (e_jump)
      call list_moves(b, (to_1(b)))
      call write_moves(table)
      call write_stays(b, .false.)
      if (goal(to_1(b)) /= next) call jump_to((to_1(b)))
    case (e_return)
      if (v > 0) then
        r = fetch(v, spare_of(v), table)
        if (type_is_real(end_type(b))) then
          call copy(xmm0, r, class_of(end_type(b)))
        else
          call widen((end_type(b)), r8, r)
        end if
      end if
      call move_kept(139)
      if (has_wide_slots) call with_memory(0, 1, 139, rsp, r15, -8_int64)
      if (has_base .and. .not. has_wide_slots) call line('stack_from t7')
      if (has_base) call line('pop t7')
      call line('return')
    case (e_branch)
      first = to_1(b)
      second = to_2(b)
      is_ordered = .true.
      if (is_folded(v)) then
        call write_flags(v, condition, table)
        if (type_is_real((a_of(v)))) is_ordered = code_of(v) /= o_equal .and. code_of(v) /= o_not_equal
      else
        r = fetch(v, rax, table)
        call two(0, 0, 133, r, r)
        condition = 5
      end if
      if (.not. is_ordered) then                     ! numbers that cannot be compared are not equal
        if (code_of(v) == o_equal) call jump_on(10, second)
        if (code_of(v) /= o_equal) call jump_on(10, first)
      end if
      if (goal(first) == next) then
        call jump_on(ieor(condition, 1), second)
      else if (goal(second) /= next .and. loop_depth(goal(second)) > loop_depth(goal(first))) then
        call jump_on(ieor(condition, 1), second)     ! one jump for each further round
        call jump_to(first)
      else
        call jump_on(condition, first)
        if (goal(second) /= next) call jump_to(second)
      end if
    case (e_switch)
      r = fetch(v, rax, table)
      if (class_of(type_of(v)) == 1) call widen((type_of(v)), rax, r)
      if (class_of(type_of(v)) == 1) r = rax
      call search_case((case_first(b)), case_first(b) + case_count(b) - 1, r, (to_1(b)))
    end select
  end subroutine write_end

  recursive subroutine search_case(first, last, r, none)       ! the cases stand in the order of their numbers
    integer, intent(in) :: first, last, r, none
    integer :: i, middle, lower
    if (are_dense(first, last)) then
      call write_jumps(first, last, r, none)
    else if (last - first < 4) then
      do i = first, last
        call compare_case((case_number(i)), r)
        call jump_on(4, (case_to(i)))
      end do
      call jump_to(none)
    else
      middle = (first + last)/2
      labels = labels + 1
      lower = labels
      call compare_case((case_number(middle)), r)
      call put_label('0f 8c >', lower)
      call search_case(middle, last, r, none)
      call put_label(':', lower)
      call search_case(first, middle - 1, r, none)
    end if
  end subroutine search_case

  ! A jump by a list of distances. Processors predict it better than several comparisons
  subroutine write_jumps(first, last, r, none)
    integer, intent(in) :: first, last, r, none
    integer(int64) :: n
    integer :: i, list
    labels = labels + 1
    list = labels
    call with_memory(0, 1, 141, rax, r, -case_number(first))
    call with_number(0, 1, 7, rax, case_number(last) - case_number(first))
    call jump_on(7, none)
    call put_label('48 8d 0d >', list)               ! lea rcx, [rip + distance]
    call line('48 8d 4c 81 04')                      ! lea rcx, [rcx + 4*rax + 4]
    call line('48 63 41 fc')                         ! movsxd rax, [rcx - 4]
    call line('48 01 c8')                            ! add rax, rcx
    call line('ff e0')                               ! jmp rax
    call put_label(':', list)
    i = first
    do n = case_number(first), case_number(last)
      if (case_number(i) == n) then
        call put_label('>', block_labels + goal(case_to(i)))                 ! from the end of these 4 bytes
        i = i + 1
      else
        call put_label('>', block_labels + goal(none))
      end if
    end do
  end subroutine write_jumps

  subroutine compare_case(n, r)
    integer(int64), intent(in) :: n
    integer, intent(in) :: r
    if (is_short(n)) then
      call with_number(0, 1, 7, r, n)
    else
      call set_number(rcx, n, 1)
      call two(0, 1, 59, r, rcx)
    end if
  end subroutine compare_case

  ! ------ Phis: at the end of a block their operands go to the places of the results, all at the same time

  subroutine write_stays(b, at_begin)                ! what has a register only in a loop comes from memory or goes there
    integer, intent(in) :: b
    logical, intent(in) :: at_begin
    integer :: i, k, count, w
    call list_stays(b, at_begin, count)
    do i = 1, count
      k = stay_now(i)
      w = stores_at(k, b, at_begin)
      if (w > 0) call move(first_slot + slot_of(w), (stay_register(k)), class_of(type_of(w)))
      w = loads_at(k, b, at_begin)
      if (w > 0) call move((stay_register(k)), first_slot + slot_of(w), class_of(type_of(w)))
    end do
  end subroutine write_stays

  subroutine write_moves(table)
    type(name_table), intent(in) :: table
    integer :: k, way, spare, r
    do
      call next_move(k, way)
      select case (way)
      case (way_none)
        return
      case (way_ring)
        spare = xmm0
        if (move_from(k) < 16) spare = rax
        call move((spare), (move_from(k)), (move_class(k)))
        move_from(k) = spare
      case (way_made)
        r = move_to(k)
        if (r >= first_slot) then
          r = rcx
          if (move_class(k) > 2) r = xmm0
        end if
        call make_again((move_value(k)), r, table)
        if (move_to(k) >= first_slot .and. move_class(k) < 5) call store_slot(r, move_to(k) - first_slot)
        if (move_to(k) >= first_slot .and. move_class(k) >= 5) call store_wide_slot(r, move_to(k) - first_slot, &
            4 - 2*(move_class(k) - 5))
        call drop_move(k)
      case default
        call move((move_to(k)), (move_from(k)), (move_class(k)))
        call drop_move(k)
      end select
    end do
  end subroutine write_moves

  subroutine move(to, from, class)
    integer, intent(in) :: to, from, class
    if (class >= 5) then
      if (class == 6) long_now = 0
      if (to < first_slot .and. from < first_slot) then
        call wide_copy(to, from)
      else if (to < first_slot) then
        call load_wide_slot(to, from - first_slot, 4 - 2*(class - 5))
      else if (from < first_slot) then
        call store_wide_slot(from, to - first_slot, 4 - 2*(class - 5))
      else
        call load_wide_slot(scratch, from - first_slot, 4 - 2*(class - 5))
        call store_wide_slot(scratch, to - first_slot, 4 - 2*(class - 5))
      end if
      long_now = 1
    else if (to < first_slot .and. from < first_slot) then
      call copy(to, from, class)
    else if (to < first_slot) then
      call load_slot(to, from - first_slot)
    else if (from < first_slot) then
      call store_slot(from, to - first_slot)
    else
      call load_slot(rcx, from - first_slot)
      call store_slot(rcx, to - first_slot)
    end if
  end subroutine move

end module machine_code
