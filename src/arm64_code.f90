! Writes the machine code for ARM64 of a procedure whose values have their registers, as machine_code.f90 does for x86-64. Values
! have the same registers by number, `register_bits` in arm64_instructions.f90 says which ones these are.
module arm64_code
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: put_text, put_byte_to, put_hexadecimal
  use names, only: name_table, put_name
  use ir, only: o_leading_zeros, o_multiply_high, o_smaller, o_larger, &
                type_bytes, type_is_real, type_is_signed, t_none, t_i8, t_i16, t_i32, t_i64, t_u8, t_u16, t_u32, t_u64, t_f32, &
                o_constant, o_address, o_procedure_address, o_local, o_parameter, o_load, o_store, o_add, o_subtract, o_multiply, &
                o_divide, o_remainder, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_negate, o_equal, o_not_equal, o_less, &
                o_less_equal, o_greater, o_greater_equal, o_convert, o_call, o_call_address, o_copy_memory, o_clear_memory, &
                o_square_root
  use values, only: code_of, type_of, x_of, y_of, z_of, index_of, scale_of, n_of, a_of, next_of, operand, block_count, first_of, &
                    end_kind, end_value, end_type, to_1, to_2, case_first, case_count, case_number, case_to, order, order_count, &
                    frame_bytes, class_of, is_constant, grow, grow_long, values_count, &
                    c_fused, c_phi, c_bits, c_select, e_jump, e_branch, e_switch, e_return, &
                    lanes_of, c_splat, c_reduce, c_quiet, c_pair, c_lane, c_swap, c_wide_call, c_second, c_rare, c_by_lane, c_given
  use value_facts, only: is_truth_of_choice
  use code_layout, only: goal, find_goals, end_of_loop, following, needs_frame, known_zeros, power_of, list_moves, next_move, &
                        drop_move, &
                         move_to, move_from, move_value, move_class, way_none, way_ring, way_made, are_dense, place_of, source_of, &
                         open_moves, add_place_move, bytes_for_calls, needs_base, argument, given_bits
  use register_calls, only: is_at_home
  use registers, only: register_of, slot_of, slots, given_slot, stays_given, &
                       has_wide_slots, is_folded, is_made_again, needs_place, is_used, &
                       enter_block, leave_block, list_stays, stay_now, stay_register, loads_at, stores_at
  use edges, only: loop_depth, loop_head
  use processor, only: holds_reals, first_slot, kept, kept_count, argument_register, register_arguments
  use a2_lines, only: a2_text, line, put_label, labels, is_empty, distance_behind_data, makes_object, open_aside, close_aside, &
                      put_asides
  use arm64_instructions, only: word, three, two_reals, three_reals, add_number, set_number, copy, access, access_at, bit_field, &
                                choose, set_from_condition, x_of_register, place_register, second_register, call_register, &
                               real_spare
  use arm64_lanes, only: lanes_copy, lanes_bits, lanes_splat, lanes_splat_real, lanes_pair, lanes_lane, lanes_swap, &
                         lanes_operation, lanes_multiply_long, lanes_fused, lanes_shift, lanes_compare, lanes_select, &
                         lanes_convert, lanes_reduce, lanes_narrow_bits, lanes_lane_bits, lanes_scratch, lanes_by_lane
  implicit none
  private
  public :: write_arm64_code

  integer, parameter :: result_register = 19, data_register = 25, frame_register = 26, stack_register = 28     ! t0, t6, t7

  ! Instructions with registers. The bits of the registers and that for 64 bits are added
  integer(int64), parameter :: i_add = 184549376_int64, i_subtract = 1258291200_int64, i_and = 167772160_int64, &
                               i_or = 704643072_int64, i_xor = 1241513984_int64, i_not_or = 706740224_int64
  integer(int64), parameter :: i_multiply = 453016576_int64, i_multiply_subtract = 453017600_int64, i_divide = 448793600_int64, &
                               i_divide_unsigned = 448792576_int64, i_left = 448798720_int64, i_right = 448799744_int64, &
                               i_right_signed = 448800768_int64
  integer(int64), parameter :: i_compare = 1795162143_int64, i_compare_number = 1895825439_int64, &
                               i_compare_negative = 822083615_int64
  integer(int64), parameter :: i_real_choose = 505416704         ! fcsel
  integer(int64), parameter :: i_real_copy = 505430016_int64, i_real_negate = 505495552_int64, i_real_root = 505528320_int64, &
                               i_real_add = 505423872_int64, &
                               i_real_subtract = 505427968_int64, i_real_multiply = 505415680_int64, &
                               i_real_divide = 505419776_int64, &
                               i_real_compare = 505421824_int64, i_real_compare_order = 505421840_int64, &
                               i_to_64 = 505593856_int64, i_to_32 = 509755392_int64
  integer(int64), parameter :: i_product_and = 520093696_int64, i_minus_product = 520126464_int64, i_product_minus = 522223616_int64
  integer(int64), parameter :: i_leading_zeros = 3670020096_int64, i_multiply_high = 2613083136_int64
  integer(int64), parameter :: i_minus_both = 522190848_int64
  integer(int64), parameter :: i_from_signed = 505544704_int64, i_from_unsigned = 505610240_int64, i_to_signed = 2654470144_int64, &
                               i_to_unsigned = 2654535680_int64, i_real_zero = 788587520_int64, &
                               i_real_number = 505417728_int64, i_load_near = 469762048_int64
  integer(int64), parameter :: i_bits_to_32 = 505872384_int64, i_bits_to_64 = 2657550336_int64, i_bits_from_32 = 505806848_int64, &
                               i_bits_from_64 = 2657484800_int64
  integer(int64), parameter :: i_push = 4162817920_int64, i_jump_if = 1409286208_int64, &
                               i_jump_register = 3592355840_int64, i_call_register = 3594452992_int64, &
                               i_address_here = 268435456_int64
  ! Conditions. The last bit turns one round
  integer, parameter :: if_equal = 0, if_not_equal = 1, if_above_or_same = 2, if_below = 3, if_negative = 4, if_above = 8, &
                        if_below_or_same = 9, if_greater_or_equal = 10, if_less = 11, if_greater = 12, if_less_or_equal = 13

  ! Below t7: the kept registers, the slots, then the variables. So one instruction reaches a slot
  integer(int64) :: frame                            ! bytes of all this
  integer(int64) :: below                            ! for the arguments of calls
  logical :: has_base                                ! t7 points to the frame
  integer(int64) :: first_bytes                      ! in front of the slots
  integer :: settled_value, settled_length           ! the value that went to memory last, and how long the text was then
  integer :: block_labels                            ! label of block b: block_labels + b
  integer :: m_base, m_index, m_scale                ! the present place in memory, m_index = -1: none
  integer(int64) :: m_distance
  logical :: is_near                                 ! no place of the procedure is farther away than 1 MB
  integer :: numbers                                 ! real numbers behind the procedure
  integer(int64), allocatable :: number(:)
  integer, allocatable :: number_label(:)

contains

  subroutine write_arm64_code(table)
    type(name_table), intent(in) :: table
    integer :: i, b, v, last
    numbers = 0
    is_near = makes_object .and. values_count < 15000
    first_bytes = 0
    do i = 1, kept_count
      if (is_used(kept(i))) first_bytes = first_bytes + 8
    end do
    if (has_wide_slots) first_bytes = iand(first_bytes + 15, -16_int64)
    frame = first_bytes + 8*slots
    if (needs_frame()) frame = frame + frame_bytes
    frame = iand(frame + 15, -16_int64)
    below = bytes_for_calls()
    has_base = frame + below > 0
    if (.not. has_base) has_base = needs_base()
    if (has_base) call line('push t7')
    if (has_base) call line('stack_to t7')
    if (frame + below > 0) call add_number(stack_register, stack_register, -frame - below, 1)
    call move_kept(0)
    settled_value = 0
    block_labels = labels
    labels = labels + block_count
    call write_arrival(table)
    call find_goals()
    last = 0
    do i = 1, order_count
      b = order(i)
      if (goal(b) /= b .and. i > 1) cycle
      if (makes_object .and. loop_head(b) == b) then
        last = end_of_loop(i)
        if (last > 0) call line('.loop')
      end if
      call put_label(':', block_labels + b)
      call write_stays(b, .true.)
      call enter_block(b)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) /= c_phi) call write_value(v, table)
        v = next_of(v)
      end do
      call write_end(b, following(i), table)
      call leave_block(b)
      if (i == last) call line('.again')
    end do
    call put_asides()
    call write_numbers()
  end subroutine write_arm64_code

  subroutine write_arrival(table)                    ! of the parameters: from their registers to where they stay
    type(name_table), intent(in) :: table
    integer :: k, v
    do k = 0, register_arguments - 1
      if (is_at_home(k + 1)) call access(8, 0, .false., x_of_register(argument_register(k)), frame_register, 16_int64 + 8*k)
    end do
    v = first_of(order(1))
    do while (v > 0)
      if (code_of(v) == c_given .and. is_real(v) .and. register_of(v) >= 0) &
        call move_place(register_of(v), argument_register(a_of(v)), class_of(type_of(v)))
      v = next_of(v)
    end do
    call open_moves()
    v = first_of(order(1))
    do while (v > 0)
      if (code_of(v) == c_given .and. (register_of(v) < 0 .or. .not. is_real(v))) then
        if (register_of(v) >= 0 .or. slot_of(v) > 0) call add_place_move(place_of(v), argument_register(a_of(v)), v, 2)
      end if
      v = next_of(v)
    end do
    call write_moves(table)
  end subroutine write_arrival

  subroutine move_kept(kind)                         ! 0: into the frame, 1: back
    integer, intent(in) :: kind
    integer(int64) :: place
    integer :: i
    place = -8
    do i = 1, kept_count
      if (.not. is_used(kept(i))) cycle
      call access(8, kind, .false., x_of_register(kept(i)), frame_register, place)
      place = place - 8
    end do
  end subroutine move_kept

  ! ------ Values in registers. All numbers of registers from here on are their bits in an instruction

  function wide_type(type) result(wide)
    integer, intent(in) :: type
    integer :: wide
    wide = 0
    if (type_bytes(type) == 8) wide = 1
  end function wide_type

  function is_real(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = type_is_real(type_of(v))
  end function is_real

  subroutine move_place(to, from, class)             ! from register to register, 0 to 31 as `registers` counts them
    integer, intent(in) :: to, from, class
    integer :: d, n
    d = x_of_register(to)
    n = x_of_register(from)
    if (to == from) return
    if (class >= 5) then
      call lanes_copy(d, n)
    else if (holds_reals(to) .and. holds_reals(from)) then
      call two_reals(i_real_copy, 1, d, n)
    else if (holds_reals(to)) then
      if (class == 1 .or. class == 3) call two_reals(i_bits_to_32, 0, d, n)
      if (class == 2 .or. class == 4) call two_reals(i_bits_to_64, 0, d, n)
    else if (holds_reals(from)) then
      if (class == 1 .or. class == 3) call two_reals(i_bits_from_32, 0, d, n)
      if (class == 2 .or. class == 4) call two_reals(i_bits_from_64, 0, d, n)
    else
      call copy(d, n, 1)
    end if
  end subroutine move_place

  subroutine copy_real(d, n)
    integer, intent(in) :: d, n
    if (d /= n) call two_reals(i_real_copy, 1, d, n)
  end subroutine copy_real

  function frame_place(v) result(distance)           ! of the address of a variable or parameter, from t7
    integer, intent(in) :: v
    integer(int64) :: distance
    distance = n_of(v) - frame
    if (code_of(v) == o_parameter) distance = 16 + 8*a_of(v) + n_of(v)
  end function frame_place

  subroutine make_again(v, r, table)                 ! writes a constant or an address into a register
    integer, intent(in) :: v, r
    type(name_table), intent(in) :: table
    if (code_of(v) == o_constant) then
      if (.not. is_real(v)) then
        call set_number(r, n_of(v), wide_type(type_of(v)))
      else if (n_of(v) == 0) then
        call word(i_real_zero + r)
      else if (short_form(n_of(v), wide_type(type_of(v))) >= 0) then
        call two_reals(i_real_number + 8192_int64*short_form(n_of(v), wide_type(type_of(v))), wide_type(type_of(v)), r, 0)
      else if (is_near) then
        call near(i_load_near + int(wide_type(type_of(v)), int64)*1073741824 + r, label_of_number(n_of(v)))
      else
        call set_number(second_register, n_of(v), wide_type(type_of(v)))
        if (type_of(v) == t_f32) call two_reals(i_bits_to_32, 0, r, second_register)
        if (type_of(v) /= t_f32) call two_reals(i_bits_to_64, 0, r, second_register)
      end if
    else if (code_of(v) == o_address .or. code_of(v) == o_procedure_address) then
      call write_address(v, r, table)
    else
      call add_number(r, frame_register, frame_place(v), 1)
    end if
  end subroutine make_again

  function short_form(n, wide) result(bits)          ! of the bits n of a real number like 1.0 or 0.5, -1: it has none
    integer(int64), intent(in) :: n
    integer, intent(in) :: wide
    integer :: bits, place, upper, half
    bits = -1
    place = 19 + 29*wide                             ! of the last of 4 bits behind the point
    if (iand(n, ishft(1_int64, place) - 1) /= 0) return
    half = 32
    if (wide == 1) half = 256
    upper = int(iand(ishft(n, -place - 6), int(2*half - 1, int64)))
    if (upper /= half .and. upper /= half - 1) return
    bits = int(iand(ishft(n, -place), 63_int64))
    if (upper == half - 1) bits = bits + 64
    if (iand(ishft(n, -31 - 32*wide), 1_int64) == 1) bits = bits + 128
  end function short_form

  function label_of_number(n) result(label)          ! the numbers stand behind the procedure
    integer(int64), intent(in) :: n
    integer :: label, i
    do i = 1, numbers
      label = number_label(i)
      if (number(i) == n) return
    end do
    numbers = numbers + 1
    call grow_long(number, numbers)
    call grow(number_label, numbers)
    labels = labels + 1
    number(numbers) = n
    number_label(numbers) = labels
    label = labels
  end function label_of_number

  subroutine write_numbers()
    integer :: i
    if (makes_object .and. numbers > 0) call line('.numbers 8')
    do i = 1, numbers
      call put_label(':', number_label(i))
      call word(iand(number(i), 4294967295_int64))
      call word(ishft(number(i), -32))
    end do
  end subroutine write_numbers

  !> The distance to the name stands behind the instructions. They read it, add it to the address behind it and jump over it
  subroutine write_address(v, r, table)
    integer, intent(in) :: v, r
    type(name_table), intent(in) :: table
    integer(int64) :: more
    more = n_of(v)
    if (makes_object) then                           ! the data stand where the linker puts them
      call put_text(a2_text, 'address_in ')
      call put_hexadecimal(a2_text, int(r, int64), 0)
      call put_byte_to(a2_text, 32)
      call put_name(a2_text, table, a_of(v))
      call put_byte_to(a2_text, 10)
      call add_number(r, r, more, 1)
      return
    end if
    call word(i_address_here + 160 + r)              ! adr r, behind the distance
    call access(4, 2, .false., second_register, r, -4_int64)
    call three(i_add, 1, r, r, second_register)
    call word(335544322_int64)                             ! b behind the distance
    call put_byte_to(a2_text, 62)                    ! >
    if (is_empty(a_of(v))) then
      call put_text(a2_text, 'data_end')
      more = more + distance_behind_data(a_of(v))
    else
      call put_name(a2_text, table, a_of(v))
    end if
    call put_byte_to(a2_text, 10)
    if (code_of(v) == o_address) call three(i_add, 1, r, r, data_register)
    call add_number(r, r, more, 1)
  end subroutine write_address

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
    if (register_of(v) >= 0) then
      r = x_of_register(register_of(v))
      return
    end if
    if (slot_of(v) == 0) then
      call make_again(v, r, table)
    else if (is_at_hand(v)) then
      if (is_real(v)) call copy_real(r, home(v))
      if (.not. is_real(v)) call copy(r, home(v), 1)
    else if (lanes_of(v) > 0) then
      call move_wide_slot(1, r, slot_of(v))
    else
      call move_slot(1, is_real(v), r, slot_of(v))
    end if
  end function fetch

  function fetch_folded(v, spare, table) result(r)   ! also if the operation shall read it from memory, which none can here
    integer, intent(in) :: v, spare
    type(name_table), intent(in) :: table
    integer :: r
    if (is_folded(v)) then
      call find_memory(v, table)
      r = spare
      call access_place((type_of(v)), 1, r)
    else
      r = fetch(v, spare, table)
    end if
  end function fetch_folded

  subroutine move_slot(kind, on_real, r, s)          ! kind 0: store, 1: load
    integer, intent(in) :: kind, r, s
    logical, intent(in) :: on_real
    integer(int64) :: distance
    distance = -(first_bytes + 8*s)
    if (s > given_slot) distance = s - given_slot
    call access(8, kind, on_real, r, frame_register, distance)
  end subroutine move_slot

  subroutine move_wide_slot(kind, r, s)              ! four slots, s is the last one with the lowest address
    integer, intent(in) :: kind, r, s
    call access(16, kind, .true., r, frame_register, -(first_bytes + 8*s))
  end subroutine move_wide_slot

  function home(v) result(r)                         ! where the result v comes, a spare one if it stands in memory
    integer, intent(in) :: v
    integer :: r
    r = 0
    if (register_of(v) >= 0) r = x_of_register(register_of(v))
  end function home

  subroutine settle(v)
    integer, intent(in) :: v
    if (register_of(v) >= 0 .or. slot_of(v) == 0) return
    if (lanes_of(v) > 0) call move_wide_slot(0, home(v), slot_of(v))
    if (lanes_of(v) == 0) call move_slot(0, is_real(v), home(v), slot_of(v))
    if (lanes_of(v) > 0) return
    settled_value = v
    settled_length = a2_text%length
  end subroutine settle

  subroutine wrap(type, r)                           ! 8 and 16 bits stand with their sign in 32
    integer, intent(in) :: type, r
    if (type_bytes(type) < 4) call bit_field(type_is_signed(type), 0, r, r, 0, 8*type_bytes(type) - 1)
  end subroutine wrap

  subroutine widen(type, to, from)                   ! to 64 bits, as parameters and results are given
    integer, intent(in) :: type, to, from
    if (type_bytes(type) == 8) then
      call copy(to, from, 1)
    else if (type_is_signed(type)) then
      call bit_field(.true., 1, to, from, 0, 31)
    else
      call three(i_or, 0, to, 31, from)              ! clears the upper half, also if both are one register
    end if
  end subroutine widen

  ! ------ Operations

  subroutine write_value(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: code, x, y
    code = code_of(v)
    if (is_folded(v) .or. code == c_quiet .or. code == c_given) return
    if (lanes_of(v) > 0) then
      call write_lanes(v, table)
      return
    end if
    select case (code)
    case (o_store)
      x = fetch((y_of(v)), 0, table)
      call find_memory(v, table)
      call access_place((type_of(v)), 0, x)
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
      call make_again(v, home(v), table)
    case (o_load)
      call write_load(v, table)
    case (o_convert)
      call write_convert(v, table)
    case (c_bits)
      if (register_of(v) < 0 .and. is_real(v) .and. is_real(x_of(v))) then
        call move_slot(0, .true., fetch((x_of(v)), 0, table), slot_of(v))
        return
      end if
      call write_bits(v, table)
    case (c_select)
      call write_choice(v, table)
    case (c_rare)
      call write_rare(v, table)
    case (c_fused)
      call write_fused(v, table)
    case (c_wide_call)
      call copy_real(0, fetch((x_of(v)), 0, table))
      if (y_of(v) > 0) call copy_real(1, fetch((y_of(v)), 1, table))
      call call_name((a_of(v)), table)
      call copy_real(home(v), 0)
    case (c_second)
      call copy_real(home(v), 1)
    case (c_lane)
      if (is_real(v)) then
        call lanes_lane(home(v), fetch((x_of(v)), 0, table), int(n_of(v)))
      else
        call lanes_lane_bits(home(v), fetch((x_of(v)), 0, table), int(n_of(v)))
      end if
    case (c_reduce)
      call lanes_reduce(home(v), fetch((x_of(v)), 0, table), int(n_of(v)), (type_of(v)), lanes_of(x_of(v)))
    case (o_negate, o_square_root)
      call write_single(v, table)
    case (o_leading_zeros)
      call three(i_leading_zeros, 0, home(v), fetch((x_of(v)), 0, table), 0)
    case (o_multiply_high)
      y = fetch((y_of(v)), 1, table)
      call three(i_multiply_high, 0, home(v), fetch((x_of(v)), 0, table), y)
    case default
      if (code >= o_equal .and. code <= o_greater_equal) then
        call write_comparison(v, table)
      else if (is_real(v)) then
        call write_real(v, table)
      else
        call write_whole(v, table)
      end if
    end select
    call settle(v)
  end subroutine write_value

  subroutine write_lanes(v, table)                   ! an operation with several lanes
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: code, x, y, z, d, bytes, full
    code = code_of(v)
    bytes = type_bytes(type_of(v))
    full = 0
    if (lanes_of(v)*bytes > 8) full = 1
    if (code == o_store) then
      y = fetch((y_of(v)), 0, table)
      call find_memory(v, table)
      call access_bytes(lanes_of(v)*bytes, 0, .true., y)
      return
    end if
    if (register_of(v) < 0 .and. slot_of(v) == 0) return
    d = home(v)
    if (code == o_load) then
      call find_memory(v, table)
      call access_bytes(lanes_of(v)*bytes, 1, .true., d)
      call settle(v)
      return
    end if
    if (code == c_rare) then
      call write_rare(v, table)
      call settle(v)
      return
    end if
    if (code == c_bits .and. is_made_again(x_of(v)) .and. is_real(x_of(v))) then
      call make_again((x_of(v)), d, table)
      call settle(v)
      return
    end if
    x = fetch((x_of(v)), 0, table)
    y = 1
    if (y_of(v) > 0) y = fetch((y_of(v)), 1, table)
    select case (code)
    case (c_wide_call)
      call lanes_copy(0, x)
      if (y_of(v) > 0) call lanes_copy(1, y)
      call call_name((a_of(v)), table)
      call lanes_copy(d, 0)
    case (c_bits)
      if (type_is_real(type_of(x_of(v))) .or. lanes_of(x_of(v)) > 0) then
        call lanes_copy(d, x)
      else
        call lanes_bits(d, x)
      end if
    case (c_splat)
      if (is_real(x_of(v))) call lanes_splat_real(d, x, bytes)
      if (.not. is_real(x_of(v))) call lanes_splat(d, x, bytes)
    case (c_pair)
      call lanes_pair(d, x, y, int(max(n_of(v), 1_int64)) - 1)
    case (c_swap)
      call lanes_swap(d, x)
    case (c_by_lane)
      call lanes_by_lane(d, x, y)
    case (c_fused)
      z = fetch((z_of(v)), real_spare, table)
      call lanes_fused(d, x, y, z, int(n_of(v)), full, (type_of(v)))
    case (c_select)
      z = fetch((z_of(v)), lanes_scratch, table)
      call lanes_select(d, x, y, z)
    case (o_convert)
      call lanes_convert(d, x, (a_of(v)), (type_of(v)), lanes_of(v))
    case (o_shift_left, o_shift_right)
      call lanes_shift(code, full, d, x, (type_of(v)), int(n_of(v)))
    case default
      if (code >= o_equal .and. code <= o_greater_equal) then
        call lanes_compare(code, full, d, x, y, (a_of(v)))
      else if (code == o_multiply .and. bytes == 8 .and. .not. is_real(v)) then
        call lanes_multiply_long(d, x, y, n_of(v) == 2)
      else
        call lanes_operation(code, full, d, x, y, (type_of(v)))
      end if
    end select
    call settle(v)
  end subroutine write_lanes

  subroutine find_memory(v, table)                   ! of a load or store. Spare: x1 and x2
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: x
    x = x_of(v)
    m_distance = n_of(v)
    if ((code_of(x) == o_local .or. code_of(x) == o_parameter)) then
      m_base = frame_register
      m_distance = m_distance + frame_place(x)
    else
      m_base = fetch(x, 1, table)
    end if
    m_index = -1
    if (index_of(v) > 0) m_index = fetch((index_of(v)), 2, table)
    m_scale = scale_of(v)
  end subroutine find_memory

  subroutine access_place(type, kind, r)             ! 0: store, 1: load
    integer, intent(in) :: type, kind, r
    integer :: way
    way = kind
    if (kind == 1 .and. type_bytes(type) < 4 .and. type_is_signed(type)) way = 3
    call access_bytes(type_bytes(type), way, type_is_real(type), r)
  end subroutine access_place

  subroutine access_bytes(bytes, way, on_real, r)    ! way: as `access` has it
    integer, intent(in) :: bytes, way, r
    logical, intent(in) :: on_real
    if (m_index < 0) then
      call access(bytes, way, on_real, r, m_base, m_distance)
    else if (m_distance == 0 .and. (m_scale == 1 .or. m_scale == bytes)) then
      call access_at(bytes, way, on_real, r, m_base, m_index, m_scale > 1)
    else
      call three(i_add + 1024*power_of(int(m_scale, int64)), 1, place_register, m_base, m_index)
      call access(bytes, way, on_real, r, place_register, m_distance)
    end if
  end subroutine access_bytes

  subroutine write_load(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    call find_memory(v, table)
    if (a_of(v) == 0) then
      call access_place((type_of(v)), 1, home(v))
    else                                             ! with the widening behind it
      call access_place((a_of(v)), 1, home(v))
      if (type_bytes(type_of(v)) == 8) call widen((a_of(v)), home(v), home(v))
    end if
  end subroutine write_load

  subroutine write_whole(v, table)                   ! an operation with two integers
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: code, type, wide, d, x, y, bits
    integer(int64) :: n
    code = code_of(v)
    type = type_of(v)
    wide = wide_type(type)
    bits = 32 + 32*wide
    d = home(v)
    y = y_of(v)
    x = fetch((x_of(v)), 0, table)
    if (is_constant(y)) then
      n = n_of(y)
      select case (code)
      case (o_add)
        call add_number(d, x, n, wide)
        call wrap(type, d)
        return
      case (o_subtract)
        if (n > -4611686018427387904_int64) then
          call add_number(d, x, -n, wide)
          call wrap(type, d)
          return
        end if
      case (o_multiply)
        if (power_of(n) >= 0) then
          call shift_left(wide, d, x, power_of(n))
          call wrap(type, d)
          return
        end if
      case (o_and)
        if (n < 9223372036854775807_int64) then
          if (power_of(n + 1) > 0) then              ! the low bits
            call bit_field(.false., wide, d, x, 0, power_of(n + 1) - 1)
            return
          end if
        end if
      case (o_shift_left)
        if (n >= 0 .and. n < bits) then
          call shift_left(wide, d, x, int(n))
          call wrap(type, d)
          return
        end if
      case (o_shift_right)
        if (n >= 0 .and. n < bits) then
          call bit_field(type_is_signed(type), wide, d, x, int(n), bits - 1)
          return
        end if
      end select
    end if
    y = fetch_folded(y, 1, table)
    select case (code)
    case (o_add)
      call three(i_add, wide, d, x, y)
    case (o_subtract)
      call three(i_subtract, wide, d, x, y)
    case (o_multiply)
      call three(i_multiply, wide, d, x, y)
    case (o_and)
      call three(i_and, wide, d, x, y)
      return
    case (o_or)
      call three(i_or, wide, d, x, y)
      return
    case (o_xor)
      call three(i_xor, wide, d, x, y)
      return
    case (o_divide, o_remainder)
      if (type_is_signed(type)) call three(i_divide, wide, second_register, x, y)
      if (.not. type_is_signed(type)) call three(i_divide_unsigned, wide, second_register, x, y)
      if (code == o_divide) call copy(d, second_register, wide)
      if (code == o_remainder) call three(i_multiply_subtract + 1024*x, wide, d, second_register, y)
    case (o_shift_left)                              ! with 64 bits, so a shift by 32 gives 0
      call three(i_left, 1, d, x, y)
    case default
      if (wide == 0) then
        call widen(type, second_register, x)
        x = second_register
      end if
      if (type_is_signed(type)) call three(i_right_signed, 1, d, x, y)
      if (.not. type_is_signed(type)) call three(i_right, 1, d, x, y)
      return
    end select
    call wrap(type, d)
  end subroutine write_whole

  subroutine shift_left(wide, d, x, n)
    integer, intent(in) :: wide, d, x, n
    integer :: bits
    bits = 32 + 32*wide
    call bit_field(.false., wide, d, x, mod(bits - n, bits), bits - 1 - n)
  end subroutine shift_left

  subroutine write_single(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: d, x, wide
    d = home(v)
    x = fetch((x_of(v)), 0, table)
    wide = wide_type(type_of(v))
    if (code_of(v) == o_square_root) then
      call two_reals(i_real_root, wide, d, x)
    else if (is_real(v)) then
      call two_reals(i_real_negate, wide, d, x)
    else
      call three(i_subtract, wide, d, 31, x)
      call wrap((type_of(v)), d)
    end if
  end subroutine write_single

  subroutine write_real(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: x, y, d
    integer(int64) :: code
    code = i_real_add
    if (code_of(v) == o_multiply) code = i_real_multiply
    if (code_of(v) == o_subtract) code = i_real_subtract
    if (code_of(v) == o_divide) code = i_real_divide
    d = home(v)
    x = fetch((x_of(v)), 0, table)
    y = fetch_folded((y_of(v)), 1, table)
    if (code_of(v) == o_smaller .or. code_of(v) == o_larger) then       ! false for a NaN, which gives y
      call three_reals(i_real_compare_order, wide_type(type_of(v)), 0, x, y)
      if (code_of(v) == o_smaller) code = i_real_choose + 4096*if_negative
      if (code_of(v) == o_larger) code = i_real_choose + 4096*if_greater
    end if
    call three_reals(code, wide_type(type_of(v)), d, x, y)
  end subroutine write_real

  subroutine write_fused(v, table)                   ! n = 0: x*y + z, 1: z - x*y, 2: x*y - z, 6: -x*y - z, with one rounding
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: x, y, z
    integer(int64) :: code
    x = fetch((x_of(v)), 0, table)
    y = fetch_folded((y_of(v)), 1, table)
    z = fetch_folded((z_of(v)), real_spare, table)
    code = i_product_and
    if (n_of(v) == 1) code = i_minus_product
    if (n_of(v) == 2) code = i_product_minus
    if (n_of(v) == 6) code = i_minus_both
    call three_reals(code + 1024*z, wide_type(type_of(v)), home(v), x, y)
  end subroutine write_fused

  subroutine write_bits(v, table)                    ! the same bits as another type
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: x, d, wide
    d = home(v)
    x = 0
    if (is_real(v) .and. is_real(x_of(v))) x = d
    x = fetch((x_of(v)), x, table)
    wide = wide_type(type_of(v))
    if (is_real(v) .and. (is_real(x_of(v)) .or. lanes_of(x_of(v)) > 0)) then
      call copy_real(d, x)
    else if (is_real(v)) then
      if (wide == 0) call two_reals(i_bits_to_32, 0, d, x)
      if (wide == 1) call two_reals(i_bits_to_64, 0, d, x)
    else if (is_real(x_of(v))) then
      if (wide == 0) call two_reals(i_bits_from_32, 0, d, x)
      if (wide == 1) call two_reals(i_bits_from_64, 0, d, x)
    else
      call copy(d, x, wide)
    end if
  end subroutine write_bits

  ! ------ Comparisons

  subroutine write_flags(v, condition, table)
    integer, intent(in) :: v
    integer, intent(out) :: condition
    type(name_table), intent(in) :: table
    integer :: code, type, x, y, wide
    code = code_of(v)
    type = a_of(v)
    wide = wide_type(type)
    x = fetch((x_of(v)), 0, table)
    y = y_of(v)
    if (type_is_real(type)) then                     ! numbers that cannot be compared are only not equal
      y = fetch(y, 1, table)
      if (code == o_equal .or. code == o_not_equal) call three_reals(i_real_compare, wide, 0, x, y)
      if (code /= o_equal .and. code /= o_not_equal) call three_reals(i_real_compare_order, wide, 0, x, y)
      condition = if_equal
      if (code == o_not_equal) condition = if_not_equal
      if (code == o_less) condition = if_negative
      if (code == o_less_equal) condition = if_below_or_same
      if (code == o_greater) condition = if_greater
      if (code == o_greater_equal) condition = if_greater_or_equal
      return
    end if
    call compare_whole(wide, x, y, table)
    condition = if_equal
    if (code == o_not_equal) condition = if_not_equal
    if (type == t_u32 .or. type == t_u64) then
      if (code == o_less) condition = if_below
      if (code == o_less_equal) condition = if_below_or_same
      if (code == o_greater) condition = if_above
      if (code == o_greater_equal) condition = if_above_or_same
    else
      if (code == o_less) condition = if_less
      if (code == o_less_equal) condition = if_less_or_equal
      if (code == o_greater) condition = if_greater
      if (code == o_greater_equal) condition = if_greater_or_equal
    end if
  end subroutine write_flags

  subroutine compare_whole(wide, x, v, table)        ! register x and the value v
    integer, intent(in) :: wide, x, v
    type(name_table), intent(in) :: table
    if (is_constant(v)) then
      call compare_number(wide, x, n_of(v))
    else
      call three(i_compare, wide, 0, x, fetch(v, 1, table))
    end if
  end subroutine compare_whole

  subroutine compare_number(wide, x, n)
    integer, intent(in) :: wide, x
    integer(int64), intent(in) :: n
    if (n >= 0 .and. n < 4096) then
      call three(i_compare_number + 1024*n, wide, 0, x, 0)
    else if (n < 0 .and. n > -4096) then
      call three(i_compare_negative - 1024*n, wide, 0, x, 0)
    else
      call set_number(second_register, n, wide)
      call three(i_compare, wide, 0, x, second_register)
    end if
  end subroutine compare_number

  subroutine write_comparison(v, table)              ! 1 or 0
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: condition
    call write_flags(v, condition, table)
    call set_from_condition(home(v), condition)
  end subroutine write_comparison

  subroutine write_choice(v, table)                  ! no load and no number changes the flags
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: condition, x, y, z
    z = z_of(v)
    if (is_folded(z)) then
      call write_flags(z, condition, table)
    else
      call compare_number(0, fetch(z, 0, table), 0_int64)
      condition = if_not_equal
    end if
    if (is_truth_of_choice(v)) then
      if (n_of(x_of(v)) == 0) condition = ieor(condition, 1)
      call set_from_condition(home(v), condition)
      return
    end if
    x = fetch((x_of(v)), 0, table)
    y = fetch((y_of(v)), 1, table)
    if (type_is_real(type_of(v))) then
      call three_reals(i_real_choose + 4096*condition, wide_type(type_of(v)), home(v), x, y)
    else
      call choose(wide_type(type_of(v)), home(v), x, y, condition)
    end if
  end subroutine write_choice

  ! The value x, also with lanes. Behind the procedure stands the call for the rare case: v0 and v1 get the argument and x, x0 the
  ! number 1 or for each lane of 8 bytes 32 bits. The result comes in v0, and nothing else changes
  subroutine write_rare(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: condition, d, z, rare, back, full
    full = lanes_of(v)*type_bytes(type_of(v))/16     ! 0: the 32 bits of two short lanes
    labels = labels + 2
    rare = labels - 1
    back = labels
    z = z_of(v)
    condition = if_not_equal
    if (lanes_of(v) > 0) then
      call lanes_narrow_bits(lanes_scratch, fetch(z, lanes_scratch, table), type_bytes(type_of(v)))
      call two_reals(i_bits_from_64, 0, 0, lanes_scratch)
      if (n_of(v) == 1) call three(i_not_or, full, 0, 31, 0)
      call compare_number(1, 0, 0_int64)
    else if (is_folded(z)) then
      call write_flags(z, condition, table)
    else
      call compare_number(0, fetch(z, 0, table), 0_int64)
    end if
    if (lanes_of(v) == 0 .and. n_of(v) == 1) condition = ieor(condition, 1)
    call jump_on(condition, rare)
    d = home(v)
    call open_aside()
    call put_label(':', rare)
    call copy_all(0, fetch((y_of(v)), 0, table), lanes_of(v))
    call copy_all(1, fetch((x_of(v)), 1, table), lanes_of(v))
    if (lanes_of(v) == 0) call set_number(0, 1_int64, 0)
    call call_name((a_of(v)), table)
    call copy_all(d, 0, lanes_of(v))
    call put_label('jump ', back)
    call close_aside()
    call copy_all(d, fetch((x_of(v)), d, table), lanes_of(v))
    call put_label(':', back)
  end subroutine write_rare

  subroutine copy_all(to, from, lanes)
    integer, intent(in) :: to, from, lanes
    if (lanes > 0) call lanes_copy(to, from)
    if (lanes == 0) call copy_real(to, from)
  end subroutine copy_all

  ! ------ Conversions

  subroutine write_convert(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: from, to, d, x
    from = a_of(v)
    to = type_of(v)
    d = home(v)
    x = fetch((x_of(v)), 0, table)
    if (type_is_real(from) .and. type_is_real(to)) then
      if (from == to) call copy_real(d, x)
      if (from == t_f32 .and. to /= t_f32) call two_reals(i_to_64, 0, d, x)
      if (from /= t_f32 .and. to == t_f32) call two_reals(i_to_32, 0, d, x)
    else if (type_is_real(to)) then
      if (type_is_signed(from)) call three(i_from_signed + 4194304*wide_type(to), wide_type(from), d, x, 0)
      if (.not. type_is_signed(from)) call three(i_from_unsigned + 4194304*wide_type(to), wide_type(from), d, x, 0)
    else if (type_is_real(from)) then                ! with 64 bits, of which a shorter type takes the low ones
      if (to == t_u64) call two_reals(i_to_unsigned, wide_type(from), d, x)
      if (to /= t_u64) call two_reals(i_to_signed, wide_type(from), d, x)
      call wrap(to, d)
    else if (type_bytes(to) == 8) then
      call widen(from, d, x)
    else
      call copy(d, x, 0)
      call wrap(to, d)
    end if
  end subroutine write_convert

  ! ------ Calls and memory

  subroutine write_call(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    call give_arguments(v, table)
    if (code_of(v) == o_call_address) then
      call word(i_address_here + 96 + 9)             ! adr x9, behind the jump
      call word(i_push + 9)
      if (makes_object) call word(i_call_register + 32)
      if (.not. makes_object) call word(i_jump_register + 32)
    else
      call call_name((a_of(v)), table)
    end if
    if (type_of(v) == t_none) return
    if (type_is_real(type_of(v))) then
      if (register_of(v) >= 0) call copy_real(x_of_register(register_of(v)), 0)
      if (slot_of(v) > 0) call move_slot(0, .true., 0, slot_of(v))
      return
    end if
    if (register_of(v) >= 0) call move_place(register_of(v), 8, class_of(type_of(v)))
    if (slot_of(v) > 0) call move_slot(0, .false., result_register, slot_of(v))
  end subroutine write_call

  subroutine call_name(name, table)
    integer, intent(in) :: name
    type(name_table), intent(in) :: table
    call put_text(a2_text, 'call ')
    call put_name(a2_text, table, name)
    call put_byte_to(a2_text, 10)
  end subroutine call_name

  ! The last operand is the first argument. An address that is called comes into x1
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
    if (code_of(v) == o_call_address) call add_place_move(1, source_of(z_of(v)), (z_of(v)), 2)
    call write_moves(table)
    do k = 0, min(y_of(v), register_arguments) - 1
      x = argument(v, k)
      r = argument_register(k)
      if (code_of(x) == o_constant) then
        call set_number(x_of_register(r), given_bits(x), 1)
      else if (is_real_register(x)) then
        call move_place(r, register_of(x), class_of(type_of(x)))
      else if (type_bytes(type_of(x)) < 8 .and. .not. is_real(x)) then
        call widen(type_of(x), x_of_register(r), x_of_register(r))
      end if
    end do
  end subroutine give_arguments

  function is_real_register(x) result(answer)
    integer, intent(in) :: x
    logical :: answer
    answer = is_real(x) .and. register_of(x) >= 0
  end function is_real_register

  subroutine give_in_memory(x, place, table)
    integer, intent(in) :: x
    integer(int64), intent(in) :: place
    type(name_table), intent(in) :: table
    integer :: r
    if (code_of(x) == o_constant) then
      r = 0
      call set_number(r, given_bits(x), 1)
      call access(8, 0, .false., r, stack_register, place)
      return
    end if
    r = fetch(x, 0, table)
    if (type_bytes(type_of(x)) < 8 .and. .not. is_real(x)) then
      call widen(type_of(x), 0, r)
      r = 0
    end if
    call access(8, 0, is_real(x), r, stack_register, place)
  end subroutine give_in_memory

  subroutine write_copy(v, table)                    ! lowest byte first
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: to, from, count, zeros
    integer(int64) :: at, bytes
    integer :: step
    if (is_constant(z_of(v))) then
      bytes = n_of(z_of(v))
      if (bytes <= 128) then
        if (bytes <= 0) return
        to = fetch((x_of(v)), 0, table)
        from = fetch((y_of(v)), 1, table)
        at = 0
        do while (at < bytes)
          step = step_of(bytes - at)
          call access(step, 1, .true., 0, from, at)
          call access(step, 0, .true., 0, to, at)
          at = at + step
        end do
        return
      end if
    end if
    count = fetch((z_of(v)), 1, table)
    to = fetch((x_of(v)), 0, table)
    from = fetch((y_of(v)), 2, table)
    call copy(1, count, 1)
    call copy(0, to, 1)
    call copy(2, from, 1)
    call word(4043341857_int64)                             ! subs x1, x1, 32. b.lo behind the loop
    call word(1409286307_int64)
    call word(2898330688_int64)                             ! ldp q0, q1, [x2], 32. stp q0, q1, [x0], 32
    call word(2894136320_int64)
    call word(4043341857_int64)                             ! subs x1, x1, 32. b.hs to the loop
    call word(1426063266_int64)
    zeros = known_zeros((z_of(v)))
    if (zeros < 5) call copy_rest(4, 1019282496_int64, 1015088128_int64)     ! ldr q0, [x2], 16. str q0, [x0], 16, and so on
    if (zeros < 4) call copy_rest(3, 4232086592_int64, 4227892224_int64)
    if (zeros < 3) call copy_rest(2, 3158328384_int64, 3154134016_int64)
    if (zeros < 2) call copy_rest(1, 2084578368_int64, 2080384000_int64)
    if (zeros < 1) call copy_rest(0, 1010832448_int64, 1006638080_int64)
  end subroutine write_copy

  subroutine copy_rest(bit, load, store)             ! if this bit of the count is set
    integer, intent(in) :: bit
    integer(int64), intent(in) :: load, store
    call word(905969761_int64 + 524288_int64*bit)          ! tbz x1, bit, behind the two
    call word(load)
    call word(store)
  end subroutine copy_rest

  function step_of(bytes) result(step)               ! as many bytes as one instruction can move
    integer(int64), intent(in) :: bytes
    integer :: step
    step = 1
    if (bytes >= 2) step = 2
    if (bytes >= 4) step = 4
    if (bytes >= 8) step = 8
    if (bytes >= 16) step = 16
  end function step_of

  subroutine write_clear(v, table)
    integer, intent(in) :: v
    type(name_table), intent(in) :: table
    integer :: to, count, step, zeros
    integer(int64) :: at, bytes
    if (is_constant(y_of(v))) then
      bytes = n_of(y_of(v))
      if (bytes <= 128) then
        if (bytes <= 0) return
        to = fetch((x_of(v)), 0, table)
        call word(1862329344_int64)                         ! movi v0.2d, 0
        at = 0
        do while (at < bytes)
          step = step_of(bytes - at)
          call access(step, 0, .true., 0, to, at)
          at = at + step
        end do
        return
      end if
    end if
    count = fetch((y_of(v)), 1, table)
    to = fetch((x_of(v)), 0, table)
    call copy(1, count, 1)
    call copy(0, to, 1)
    call word(1862329344_int64)
    call word(4043341857_int64)                             ! subs x1, x1, 32. b.lo behind the loop
    call word(1409286275_int64)
    call word(2894135296_int64)                             ! stp q0, q0, [x0], 32
    call word(4043341857_int64)
    call word(1426063298_int64)                             ! b.hs to the loop
    zeros = known_zeros((y_of(v)))
    if (zeros < 5) call clear_rest(4, 1015088128_int64)
    if (zeros < 4) call clear_rest(3, 4227892224_int64)
    if (zeros < 3) call clear_rest(2, 3154134016_int64)
    if (zeros < 2) call clear_rest(1, 2080384000_int64)
    if (zeros < 1) call clear_rest(0, 1006638080_int64)
  end subroutine write_clear

  subroutine clear_rest(bit, store)
    integer, intent(in) :: bit
    integer(int64), intent(in) :: store
    call word(905969729_int64 + 524288_int64*bit)          ! tbz x1, bit, behind the next
    call word(store)
  end subroutine clear_rest

  ! ------ Ends of blocks

  subroutine near(instruction, label)                ! an instruction with the distance to a label
    integer(int64), intent(in) :: instruction
    integer, intent(in) :: label
    call put_text(a2_text, 'near ')
    call put_hexadecimal(a2_text, instruction, 8)
    call put_label(' ', label)
  end subroutine near

  subroutine jump_to(b)
    integer, intent(in) :: b
    call put_label('jump ', block_labels + goal(b))
  end subroutine jump_to

  subroutine jump_on(condition, label)               ! the opposite condition jumps over the jump, which reaches farther
    integer, intent(in) :: condition, label
    if (is_near) then
      call near(i_jump_if - 64 + condition, label)
      return
    end if
    call word(i_jump_if + ieor(condition, 1))
    call put_label('jump ', label)
  end subroutine jump_on

  subroutine write_end(b, next, table)
    integer, intent(in) :: b, next
    type(name_table), intent(in) :: table
    integer :: v, r, condition, first, second
    v = end_value(b)
    select case (end_kind(b))
    case (e_jump)
      call list_moves(b, (to_1(b)))
      call write_moves(table)
      call write_stays(b, .false.)
      if (goal(to_1(b)) /= next) call jump_to((to_1(b)))
    case (e_return)
      if (v > 0) then
        r = fetch(v, 0, table)
        if (type_is_real(end_type(b))) then
          call copy_real(0, r)
        else
          call widen((end_type(b)), result_register, r)
        end if
      end if
      call move_kept(1)
      if (has_base) call line('stack_from t7')
      if (has_base) call line('pop t7')
      call line('return')
    case (e_branch)
      first = to_1(b)
      second = to_2(b)
      if (is_folded(v)) then
        call write_flags(v, condition, table)
      else
        call compare_number(0, fetch(v, 0, table), 0_int64)
        condition = if_not_equal
      end if
      if (goal(first) == next) then
        call jump_on(ieor(condition, 1), block_labels + goal(second))
      else if (goal(second) /= next .and. loop_depth(goal(second)) > loop_depth(goal(first))) then
        call jump_on(ieor(condition, 1), block_labels + goal(second))
        call jump_to(first)
      else
        call jump_on(condition, block_labels + goal(first))
        if (goal(second) /= next) call jump_to(second)
      end if
    case (e_switch)
      r = fetch(v, 0, table)
      if (class_of(type_of(v)) == 1) then
        call widen((type_of(v)), 0, r)
        r = 0
      end if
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
        call compare_number(1, r, (case_number(i)))
        call jump_on(if_equal, block_labels + goal(case_to(i)))
      end do
      call jump_to(none)
    else
      middle = (first + last)/2
      labels = labels + 1
      lower = labels
      call compare_number(1, r, (case_number(middle)))
      call jump_on(if_less, lower)
      call search_case(middle, last, r, none)
      call put_label(':', lower)
      call search_case(first, middle - 1, r, none)
    end if
  end subroutine search_case

  subroutine write_jumps(first, last, r, none)       ! a jump into a list of jumps, as on x86-64
    integer, intent(in) :: first, last, r, none
    integer(int64) :: n
    integer :: i
    call add_number(second_register, r, -case_number(first), 1)
    call compare_number(1, second_register, case_number(last) - case_number(first))
    call jump_on(if_above, block_labels + goal(none))
    call word(i_address_here + 96)                   ! adr x0, behind the jump
    call three(184549376_int64 + 2*1024, 1, 0, 0, second_register)         ! add x0, x0, 4*x17
    call word(i_jump_register)
    i = first
    do n = case_number(first), case_number(last)
      if (case_number(i) == n) then
        call jump_to((case_to(i)))
        i = i + 1
      else
        call jump_to(none)
      end if
    end do
  end subroutine write_jumps

  ! ------ Moves at the end of a block, see code_layout.f90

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
    integer :: k, way, spare, r, to
    logical :: on_real
    do
      call next_move(k, way)
      if (way == way_none) return
      on_real = move_class(k) > 2
      if (way == way_ring) then
        spare = 0
        if (holds_reals(move_from(k))) spare = 16
        call move((spare), (move_from(k)), (move_class(k)))
        move_from(k) = spare
        cycle
      end if
      if (way == way_made) then
        to = move_to(k)
        r = 0
        if (to < first_slot) r = x_of_register(to)
        call make_again((move_value(k)), r, table)
        if (to >= first_slot) call move_slot(0, on_real, r, to - first_slot)
      else
        call move((move_to(k)), (move_from(k)), (move_class(k)))
      end if
      call drop_move(k)
    end do
  end subroutine write_moves

  subroutine move(to, from, class)                   ! places: registers, or 32 + slot
    integer, intent(in) :: to, from, class
    if (to < first_slot .and. from < first_slot) then
      call move_place(to, from, class)
    else if (class >= 5) then
      if (to < first_slot) call move_wide_slot(1, x_of_register(to), from - first_slot)
      if (to >= first_slot .and. from < first_slot) call move_wide_slot(0, x_of_register(from), to - first_slot)
      if (to < first_slot .or. from < first_slot) return
      call move_wide_slot(1, 1, from - first_slot)
      call move_wide_slot(0, 1, to - first_slot)
    else if (to < first_slot) then
      call move_slot(1, holds_reals(to), x_of_register(to), from - first_slot)
    else if (from < first_slot) then
      call move_slot(0, holds_reals(from), x_of_register(from), to - first_slot)
    else
      call move_slot(1, .false., 1, from - first_slot)
      call move_slot(0, .false., 1, to - first_slot)
    end if
  end subroutine move

end module arm64_code
