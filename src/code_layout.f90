! What the machine code of every processor needs: where jumps lead, and the moves at the end of a block. Places are registers, 0 to 31,
! or first_slot + slot.
module code_layout
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: o_constant, o_local, o_multiply, o_parameter, o_call, o_call_address, t_u32, t_f32
  use values, only: code_of, type_of, x_of, y_of, n_of, next_of, operand, operand_from, block_count, first_of, end_kind, to_1, &
                    to_2, order, order_count, class_of, lanes_of, is_constant, grow, c_phi, c_given, e_jump, e_branch, &
                    case_number
  use edges, only: loop_head
  use registers, only: register_of, slot_of, is_made_again, enter_block, leave_block, list_stays
  use register_calls, only: is_at_home
  use processor, only: first_slot, register_arguments
  implicit none
  private
  public :: goal, find_goals, end_of_loop, following, needs_frame, known_zeros, power_of, has_register, place_or_none
  public :: stands_in_slot, are_dense, place_of, source_of, open_moves, add_place_move, bytes_for_calls, needs_base, argument, &
            given_bits
  public :: list_moves, next_move, drop_move, move_to, move_from, move_value, move_class, way_none, way_ring, way_made, way_copy

  integer, allocatable :: goal(:)                    ! where a jump to a block leads, behind blocks without any instruction
  integer :: move_count
  integer, allocatable :: move_to(:), move_from(:), move_value(:), move_class(:)

  integer, parameter :: way_none = 0, way_copy = 1   ! no move is left, a copy from place to place
  integer, parameter :: way_ring = 2                 ! the value has to wait in a spare register, from where it moves later
  integer, parameter :: way_made = 3                 ! a constant or an address is made at its place

contains

  function needs_frame() result(answer)
    logical :: answer
    integer :: i, v
    answer = .true.
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        if (code_of(v) == o_local) return
        v = next_of(v)
      end do
    end do
    answer = .false.
  end function needs_frame

  ! Below everything else the frame has room for arguments. That of the first ones belongs to the called procedure, which can store them
  function bytes_for_calls() result(bytes)
    integer(int64) :: bytes
    integer :: i, v, count
    count = 0
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        if (code_of(v) == o_call .or. code_of(v) == o_call_address) count = max(count, register_arguments, y_of(v))
        v = next_of(v)
      end do
    end do
    bytes = iand(8_int64*count + 15, -16_int64)      ! at each call the stack is at a multiple of 16, as C expects it
  end function bytes_for_calls

  function needs_base() result(answer)               ! for something in memory, if the frame is empty: parameters
    logical :: answer
    integer :: i, v
    answer = .true.
    do i = 1, register_arguments
      if (is_at_home(i)) return
    end do
    do i = 1, order_count
      v = first_of(order(i))
      do while (v > 0)
        if (code_of(v) == o_parameter) return
        if (code_of(v) == c_given) then
          if (slot_of(v) > 0) return
        end if
        v = next_of(v)
      end do
    end do
    answer = .false.
  end function needs_base

  function argument(v, k) result(x)
    integer, intent(in) :: v, k
    integer :: x
    x = operand(x_of(v) + y_of(v) - 1 - k)
  end function argument

  function given_bits(x) result(n)                   ! a constant with 64 bits
    integer, intent(in) :: x
    integer(int64) :: n
    n = n_of(x)
    if (type_of(x) == t_u32 .or. type_of(x) == t_f32) n = iand(n, 4294967295_int64)
  end function given_bits

  function following(i) result(b)                    ! the next block that is written, 0: none
    integer, intent(in) :: i
    integer :: b, k
    b = 0
    do k = i + 1, order_count
      if (goal(order(k)) == order(k)) then
        b = order(k)
        return
      end if
    end do
  end function following

  subroutine find_goals()
    integer :: i, b, steps, count
    call grow(goal, block_count + 1)
    do i = 1, block_count
      goal(i) = i
    end do
    do i = 1, order_count
      b = order(i)
      if (end_kind(b) /= e_jump .or. first_of(b) /= 0) cycle
      call list_stays(b, .true., count)
      if (count > 0) cycle
      call list_stays(b, .false., count)
      if (count > 0) cycle
      call enter_block(b)
      call list_moves(b, to_1(b))
      call leave_block(b)
      if (move_count == 0) goal(b) = to_1(b)
    end do
    do i = 1, order_count
      b = order(i)
      do steps = 1, order_count
        if (goal(goal(b)) == goal(b) .or. goal(goal(b)) == b) exit
        goal(b) = goal(goal(b))
      end do
    end do
    do i = 1, order_count                            ! a loop of empty blocks
      b = order(i)
      if (goal(goal(b)) /= goal(b)) goal(b) = b
    end do
  end subroutine find_goals

  ! The place in order of the block that jumps back to the block at place i, if only blocks of this loop stand between them, or 0
  function end_of_loop(i) result(last)
    integer, intent(in) :: i
    integer :: last, k, b
    last = 0
    do k = i, order_count
      b = order(k)
      if (loop_head(b) /= order(i)) return
      if (goal(b) /= b .and. k > i) cycle
      if (end_kind(b) /= e_jump .and. end_kind(b) /= e_branch) cycle
      if (goal(to_1(b)) == order(i)) last = k
      if (end_kind(b) == e_branch) then
        if (goal(to_2(b)) == order(i)) last = k
      end if
    end do
  end function end_of_loop

  function known_zeros(v) result(bits)               ! the last binary digits that are 0 in any case, up to 5
    integer, intent(in) :: v
    integer :: bits
    integer(int64) :: n
    bits = 0
    if (code_of(v) == o_constant) then
      n = n_of(v)
    else if (code_of(v) == o_multiply) then
      if (.not. is_constant(y_of(v))) return
      n = n_of(y_of(v))
    else
      return
    end if
    do while (bits < 5 .and. iand(n, 1_int64) == 0)
      n = n/2
      bits = bits + 1
    end do
  end function known_zeros

  function power_of(n) result(p)                     ! n = 2**p, or -1
    integer(int64), intent(in) :: n
    integer :: p
    do p = 0, 30
      if (ishft(1_int64, p) == n) return
    end do
    p = -1
  end function power_of

  function has_register(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = register_of(v) >= 0 .and. .not. is_made_again(v)
  end function has_register

  function place_or_none(v) result(r)                ! the register of v, -1: none
    integer, intent(in) :: v
    integer :: r
    r = -1
    if (.not. is_made_again(v)) r = register_of(v)
  end function place_or_none

  function stands_in_slot(v) result(answer)          ! an instruction can read it there
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (is_made_again(v)) return
    if (register_of(v) < 0) answer = slot_of(v) > 0
  end function stands_in_slot

  function place_of(v) result(p)
    integer, intent(in) :: v
    integer :: p
    p = register_of(v)
    if (p < 0) p = first_slot + slot_of(v)
  end function place_of

  ! At least five cases, and a list for all numbers from the first to the last one has at most two thirds without a case
  function are_dense(first, last) result(answer)
    integer, intent(in) :: first, last
    logical :: answer
    answer = .false.
    if (last - first < 4) return
    if (case_number(first) < -1000000 .or. case_number(last) > 1000000) return
    answer = case_number(last) - case_number(first) < min(3*(last - first + 1), 1024)
  end function are_dense

  subroutine list_moves(b, s)                        ! from block b to s
    integer, intent(in) :: b, s
    integer :: v, k, x
    move_count = 0
    v = first_of(s)
    do while (v > 0)
      if (code_of(v) /= c_phi) return
      x = 0
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (operand_from(k) == b) x = operand(k)
      end do
      if (x > 0) call add_move(v, x)
      v = next_of(v)
    end do
  end subroutine list_moves

  subroutine open_moves()
    move_count = 0
  end subroutine open_moves

  subroutine add_move(v, x)
    integer, intent(in) :: v, x
    integer :: class
    class = class_of(type_of(v))
    if (lanes_of(v) > 0) class = 5
    if (lanes_of(v) == 2) class = 6                  ! 16 bytes
    call add_place_move(place_of(v), source_of(x), x, class)
  end subroutine add_move

  function source_of(x) result(from)                 ! -1: made at the place where it goes
    integer, intent(in) :: x
    integer :: from
    from = -1
    if (is_made_again(x)) return
    from = place_of(x)
    if (from == first_slot) from = -1
  end function source_of

  subroutine add_place_move(to, from, x, class)      ! x: the value, which only counts for from = -1
    integer, intent(in) :: to, from, x, class
    if (from == to) return
    move_count = move_count + 1
    call grow(move_to, move_count)
    call grow(move_from, move_count)
    call grow(move_value, move_count)
    call grow(move_class, move_count)
    move_to(move_count) = to
    move_from(move_count) = from
    move_value(move_count) = x
    move_class(move_count) = class
  end subroutine add_place_move

  function is_needed(p) result(answer)               ! another move still reads the place
    integer, intent(in) :: p
    logical :: answer
    integer :: k
    answer = .false.
    do k = 1, move_count
      if (move_from(k) == p) answer = .true.
    end do
  end function is_needed

  !> Which move comes next. All happen at the same time, so none may overwrite a place that another one still reads
  subroutine next_move(chosen, way)
    integer, intent(out) :: chosen, way
    integer :: k
    chosen = 0
    way = way_none
    if (move_count == 0) return
    do k = 1, move_count
      if (move_from(k) < 0) cycle
      if (.not. is_needed((move_to(k)))) then
        chosen = k
        way = way_copy
        return
      end if
    end do
    do k = 1, move_count
      if (move_from(k) >= 0) chosen = k
    end do
    way = way_ring
    if (chosen > 0) return
    chosen = 1                                       ! only constants and addresses are left
    way = way_made
  end subroutine next_move

  subroutine drop_move(k)
    integer, intent(in) :: k
    move_to(k) = move_to(move_count)
    move_from(k) = move_from(move_count)
    move_value(k) = move_value(move_count)
    move_class(k) = move_class(move_count)
    move_count = move_count - 1
  end subroutine drop_move

end module code_layout
