! A kernel as machine code for Intel graphics, see docs/eu.md: eight rounds at once, one in each lane.
!
! The operations are read once. The stack keeps what a value is, not where it was calculated, and an instruction is only made
! when a value is needed.
module eu_code
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, put_byte_to
  use ir
  use eu_instructions
  implicit none
  private
  public :: is_kernel, write_kernel, no_problem, too_many_values

  integer, parameter :: no_problem = 0, too_many_values = -1

  ! What stands on the stack. e_one: the same number for all lanes, in a part of a register. e_lanes: one for each lane.
  ! e_condition: the bits of f0.0, only directly in front of an if. e_parameter, e_place: the address of parameter n, of byte n
  ! of the local memory
  integer, parameter :: e_number = 1, e_one = 2, e_lanes = 3, e_condition = 4, e_parameter = 5, e_place = 6

  type :: entry
    integer :: kind = e_number
    integer :: type = t_i32
    integer :: register = 0
    integer :: byte = 0
    integer(int64) :: n = 0
  end type entry

  type :: branch                                     ! an if that is not yet at its end
    integer :: start, middle                         ! its instruction, that of else or 0
    integer :: result, type                          ! register for the value that both parts leave
  end type branch

  integer, parameter :: last_register = 126, message_register = 127, most_branches = 64
  integer, parameter :: small_numbers = 128          ! a bit of the control register: real numbers below the normal ones exist

  type(entry), allocatable :: stack(:)
  integer :: depth
  type(branch) :: open(most_branches)
  integer :: open_count
  integer :: uses(0:message_register)                ! how many entries need a register
  integer :: place_count                             ! local memory that is a register: from byte on, its size
  integer(int64) :: place_byte(last_register)
  integer :: place_size(last_register), place_register(last_register)
  integer :: round_register
  type(eu_instruction), allocatable :: made(:)
  integer :: made_count
  logical :: fits, has_room

contains

  function is_kernel(list, first, last) result(answer)
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    logical :: answer
    integer :: i
    answer = .false.
    do i = first, last
      if (list%op(i)%code == o_round) answer = .true.
    end do
  end function is_kernel

  ! first: o_procedure, last: o_end_procedure. problem: the operation that has no machine code here, or one of the two above
  subroutine write_kernel(list, first, last, code, problem)
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    type(buffer), intent(inout) :: code
    integer, intent(out) :: problem
    integer :: i, k, next
    integer(int64) :: low, high
    if (allocated(stack)) deallocate (stack, made)
    allocate (stack(last - first + 1), made(200))
    depth = 0
    open_count = 0
    place_count = 0
    made_count = 0
    fits = .true.
    has_room = .true.
    call start_kernel(list, first, last)
    problem = no_problem
    do i = first + 1, last - 1
      next = i + 1
      do while (is_remark(list%op(next)%code))
        next = next + 1
      end do
      if (.not. is_remark(list%op(i)%code)) call translate(list%op(i), list%op(next)%code)
      if (.not. fits) problem = i
      if (.not. has_room) problem = too_many_values
      if (problem /= no_problem) return
    end do
    if (open_count > 0) then                         ! an if without its end
      problem = last
      return
    end if
    call end_kernel()
    do i = 1, made_count
      call encode_instruction(made(i), low, high)
      do k = 0, 7
        call put_byte_to(code, int(iand(ishft(low, -8*k), 255_int64)))
      end do
      do k = 0, 7
        call put_byte_to(code, int(iand(ishft(high, -8*k), 255_int64)))
      end do
    end do
  end subroutine write_kernel

  function is_remark(code) result(answer)            ! what only helps an optimiser. No load is moved or left out here
    integer, intent(in) :: code
    logical :: answer
    answer = code == o_object .or. code == o_fence .or. code == o_any_order .or. code == o_variable .or. code == o_vectors .or. &
             code == o_rounded .or. code == o_distant .or. code == o_nest .or. code == o_spares .or. &
             code == o_changes .or. code == o_waits
  end function is_remark

  subroutine start_kernel(list, first, last)
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    type(eu_operand) :: control
    integer :: i, parameters, lanes, start
    logical :: counts
    parameters = 0
    counts = .false.
    do i = first, last
      if (list%op(i)%code == o_parameter) parameters = max(parameters, int(list%op(i)%n) + 1)
      if (list%op(i)%code == o_round .and. list%op(i)%n == 0) counts = .true.
    end do
    do i = 0, message_register
      uses(i) = 0
      if (i <= (8*parameters + register_bytes - 1)/register_bytes) uses(i) = 1
    end do
    control = nothing(eu_ud)
    control%register = r_control
    call add(eu_or, control, control, number(int(small_numbers, int64), eu_ud))
    made(made_count)%x%step = 0
    call only_once()
    made(made_count)%switches = .true.
    if (.not. counts) return
    call take(1, round_register)
    call take(1, lanes)
    call take(1, start)
    call add(eu_mov, lanes_at(lanes, eu_w), number(int(z'76543210', int64), eu_v))
    made(made_count)%for_all = .true.
    call add(eu_shl, lanes_at(start, eu_d), one_at(0, 4, eu_d), number(3_int64, eu_d))
    call only_once()
    call add(eu_add, lanes_at(round_register, eu_d), one_at(start, 0, eu_d), lanes_at(lanes, eu_w))
    made(made_count)%for_all = .true.
    uses(lanes) = 0
    uses(start) = 0
  end subroutine start_kernel

  subroutine end_kernel()
    call add(eu_mov, lanes_at(message_register, eu_ud), lanes_at(0, eu_ud))
    made(made_count)%for_all = .true.
    call send(nothing(eu_ud), message_register, to_spawner, end_message())
    made(made_count)%for_all = .true.
    made(made_count)%is_last = .true.
  end subroutine end_kernel

  ! ------ Operations

  subroutine translate(op, next)
    type(operation), intent(in) :: op
    integer, intent(in) :: next                      ! code of the operation behind it
    type(entry) :: x, y
    select case (op%code)
    case (o_constant)
      call push(entry(e_number, op%type, 0, 0, op%n))
      if (.not. is_known(op%type)) fits = .false.
    case (o_round)
      if (op%n == 0) call push(entry(e_lanes, t_i32, round_register, 0, 0_int64))
      if (op%n == 1) call push(entry(e_one, t_i32, 0, 24, 0_int64))
      if (op%n == 2) call push(entry(e_one, t_i32, 0, 28, 0_int64))
      if (op%n < 0 .or. op%n > 2) fits = .false.
    case (o_parameter)
      call push(entry(e_parameter, t_u64, 0, 0, op%n))
    case (o_local)
      call push(entry(e_place, t_u64, 0, 0, op%n))
    case (o_duplicate)
      call pop(x)
      call push(x)
      call push(x)
      call release(x)
    case (o_discard)
      call pop(x)
      call release(x)
    case (o_load)
      call load(op%type)
    case (o_store, o_assign)
      call store(op%type, op%code == o_assign)
    case (o_add, o_subtract, o_multiply, o_and, o_or, o_xor, o_shift_left, o_shift_right)
      call pop(y)
      call pop(x)
      call calculate(op%code, op%type, x, y)
    case (o_negate)
      call pop(x)
      call negate(op%type, x)
    case (o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal)
      call pop(y)
      call pop(x)
      call compare(op%code, op%type, x, y, next == o_if)
    case (o_convert)
      call pop(x)
      call convert(op%a, op%type, x)
    case (o_if)
      call start_branch(op%type)
    case (o_else)
      call other_part()
    case (o_end)
      call end_branch()
    case (o_return)
      if (op%type /= t_none .or. open_count > 0 .or. next /= o_end_procedure) fits = .false.
    case default
      fits = .false.
    end select
  end subroutine translate

  subroutine load(type)
    integer, intent(in) :: type
    type(entry) :: address
    integer :: register, from
    call pop(address)
    if (.not. is_known(type)) fits = .false.
    if (.not. fits) return
    select case (address%kind)
    case (e_parameter)
      call push(entry(e_one, type, 1 + int(address%n)/4, 8*mod(int(address%n), 4), 0_int64))
    case (e_place)
      call find_place(address%n, type, register)
      call push(entry(e_lanes, type, register, 0, 0_int64))
    case default
      call take(registers_of(type), register)
      from = address%register
      if (address%kind /= e_lanes) then
        call take(2, from)
        call copy(address, from)
      end if
      call send(lanes_at(register, eu_ud), from, to_memory, read_lanes(type_bytes(type)))
      if (address%kind /= e_lanes) call give_back(2, from)
      call release(address)
      call push_new(type, register)
    end select
  end subroutine load

  subroutine store(type, stays)
    integer, intent(in) :: type
    logical, intent(in) :: stays                     ! the value stays on the stack
    type(entry) :: address, x
    integer :: register, size
    call pop(x)
    call pop(address)
    if (.not. is_known(type) .or. .not. is_value(x) .or. address%kind == e_parameter) fits = .false.
    if (.not. fits) return
    size = registers_of(type)
    x%type = type
    if (address%kind == e_place) then
      call find_place(address%n, type, register)
      call keep_from(register)
      call copy(x, register)
    else
      call take(2 + size, register)
      call copy(address, register)
      call copy(x, register + 2)
      call send(nothing(eu_ud), register, to_memory, write_lanes(type_bytes(type)))
      call give_back(2 + size, register)
    end if
    if (stays) call push(x)
    call release(x)
    call release(address)
  end subroutine store

  subroutine calculate(code, type, first, second)
    integer, intent(in) :: code, type
    type(entry), intent(in) :: first, second
    type(entry) :: x, y
    integer :: action, as, register
    x = first
    y = second
    if (code == o_add .and. x%kind == e_place .and. y%kind == e_number) then
      x%n = x%n + y%n
      call push(x)
      return
    end if
    if (.not. is_known(type) .or. .not. is_value(x) .or. .not. is_value(y)) fits = .false.
    as = signed_form(type)                           ! the lowest bits do not depend on the sign
    select case (code)
    case (o_add)
      action = eu_add
    case (o_subtract)
      action = eu_add
      if (y%kind == e_number) y%n = opposite(y%n, type)
    case (o_multiply)
      action = eu_mul
      if (type_bytes(type) == 8) then
        if (x%kind == e_number) call swap(x, y)
        if (y%kind /= e_number) fits = .false.
        if (popcnt(y%n) /= 1) fits = .false.
        y%n = trailz(y%n)
        action = eu_shl
      end if
    case (o_and)
      action = eu_and
    case (o_or)
      action = eu_or
    case (o_xor)
      action = eu_xor
    case (o_shift_left)
      action = eu_shl
    case default
      action = eu_shr
      if (type_is_signed(type)) action = eu_asr
      if (.not. type_is_signed(type)) as = eu_form(type)
    end select
    if (type_is_real(type) .and. action /= eu_add .and. action /= eu_mul) fits = .false.
    if (type_bytes(type) == 8) then
      if (action == eu_and .or. action == eu_or .or. action == eu_xor) fits = .false.
      if (action /= eu_add .and. y%kind /= e_number) fits = .false.
    end if
    if (.not. fits) return
    if (x%kind == e_number .and. y%kind /= e_number .and. is_commutative(code)) call swap(x, y)
    if (x%kind == e_number) call put_in_register(x)
    if (y%kind == e_number .and. .not. is_short(y)) call put_in_register(y)
    call take(registers_of(type), register)
    if (code == o_subtract .and. y%kind /= e_number .and. second%kind /= e_number) then
      call add(action, lanes_at(register, as), operand(x, as), negated(operand(y, as)))
    else
      call add(action, lanes_at(register, as), operand(x, as), operand(y, as))
    end if
    call release(x)
    call release(y)
    call push_new(type, register)
  end subroutine calculate

  subroutine negate(type, x)
    integer, intent(in) :: type
    type(entry), intent(inout) :: x
    integer :: register
    if (.not. is_known(type) .or. .not. is_value(x)) fits = .false.
    if (.not. fits) return
    if (x%kind == e_number) then
      x%n = opposite(x%n, type)
      call push(x)
      return
    end if
    call take(registers_of(type), register)
    call add(eu_mov, lanes_at(register, signed_form(type)), negated(operand(x, signed_form(type))))
    call release(x)
    call push_new(type, register)
  end subroutine negate

  subroutine compare(code, type, first, second, is_for_if)
    integer, intent(in) :: code, type
    type(entry), intent(in) :: first, second
    logical, intent(in) :: is_for_if
    type(entry) :: x, y
    integer :: condition, register
    x = first
    y = second
    if (.not. is_known(type) .or. .not. is_value(x) .or. .not. is_value(y)) fits = .false.
    if (.not. fits) return
    condition = condition_of(code)
    if (x%kind == e_number .and. y%kind /= e_number) then
      call swap(x, y)
      condition = mirrored(condition)
    end if
    if (x%kind == e_number) call put_in_register(x)
    if (y%kind == e_number .and. .not. is_short(y)) call put_in_register(y)
    call add(eu_cmp, nothing(eu_form(type)), operand(x, eu_form(type)), operand(y, eu_form(type)))
    made(made_count)%condition = condition
    call release(x)
    call release(y)
    if (is_for_if) then
      call push(entry(e_condition, t_i32, 0, 0, 0_int64))
      return
    end if
    call take(1, register)
    call add(eu_mov, lanes_at(register, eu_d), number(0_int64, eu_d))
    call add(eu_mov, lanes_at(register, eu_d), number(1_int64, eu_d))
    made(made_count)%is_conditional = .true.
    call push_new(t_i32, register)
  end subroutine compare

  subroutine convert(before, after, x)
    integer, intent(in) :: before, after
    type(entry), intent(inout) :: x
    type(eu_operand) :: from
    integer :: register
    if (.not. is_known(before) .or. .not. is_known(after) .or. .not. is_value(x)) fits = .false.
    if (type_is_real(before) .and. type_bytes(after) == 8) fits = .false.
    if (type_is_real(after) .and. type_bytes(before) == 8) fits = .false.
    if (.not. fits) return
    x%type = before
    if (type_is_real(before) .eqv. type_is_real(after)) then           ! the same bits, or fewer, or more
      if (x%kind == e_number) then
        if (after == t_i32 .or. (before == t_i32 .and. type_bytes(after) == 8)) x%n = with_sign(x%n)
        if (after == t_u32 .or. (before == t_u32 .and. type_bytes(after) == 8)) x%n = iand(x%n, int(z'ffffffff', int64))
      end if
      if (x%kind == e_number .or. x%kind == e_one .and. type_bytes(after) <= type_bytes(before) .or. &
          type_bytes(after) == type_bytes(before)) then
        x%type = after
        call push(x)
        return
      end if
    end if
    call take(registers_of(after), register)
    from = operand(x, eu_form(before))
    if (type_bytes(after) < type_bytes(before)) from = low_halves_at(x%register, eu_form(after))
    if (x%kind == e_number) from = number(x%n, eu_form(before))
    call add(eu_mov, lanes_at(register, eu_form(after)), from)
    call release(x)
    call push_new(after, register)
  end subroutine convert

  ! ------ Branches. The EU keeps which lanes are on, from if to endif

  subroutine start_branch(type)
    integer, intent(in) :: type
    type(entry) :: x
    integer :: i, k, register
    call pop(x)
    if (open_count == most_branches .or. .not. is_value(x)) fits = .false.
    if (type /= t_none) then
      if (.not. is_known(type)) fits = .false.
    end if
    if (.not. fits) return
    if (x%kind /= e_condition) then
      if (x%kind == e_number) call put_in_register(x)
      call add(eu_cmp, nothing(eu_d), operand(x, eu_d), number(0_int64, eu_d))
      made(made_count)%condition = when_not_equal
      call release(x)
    end if
    do i = 1, depth                                  ! a store in one part must not change what the stack holds
      if (stack(i)%kind /= e_lanes) cycle
      do k = 1, place_count
        if (place_register(k) == stack(i)%register) call move_away(stack(i))
      end do
    end do
    register = 0
    if (type /= t_none) call take(registers_of(type), register)
    call add(eu_if, nothing(eu_ud), nothing(eu_ud))
    made(made_count)%is_conditional = .true.
    open_count = open_count + 1
    open(open_count) = branch(made_count, 0, register, type)
  end subroutine start_branch

  subroutine other_part()
    if (open_count == 0) fits = .false.
    if (.not. fits) return
    call leave_result()
    call add(eu_else, nothing(eu_ud), nothing(eu_ud))
    open(open_count)%middle = made_count
  end subroutine other_part

  subroutine end_branch()
    integer :: start, middle
    if (open_count == 0) fits = .false.
    if (.not. fits) return
    call leave_result()
    call add(eu_endif, nothing(eu_ud), nothing(eu_ud))
    made(made_count)%jump = eu_bytes
    start = open(open_count)%start
    middle = open(open_count)%middle
    made(start)%join = eu_bytes*(made_count - start)
    made(start)%jump = made(start)%join
    if (middle > 0) then
      made(start)%jump = eu_bytes*(middle + 1 - start)
      made(middle)%jump = eu_bytes*(made_count - middle)
      made(middle)%join = made(middle)%jump
    end if
    if (open(open_count)%type /= t_none) call push_new(open(open_count)%type, open(open_count)%result)
    open_count = open_count - 1
  end subroutine end_branch

  subroutine leave_result()
    type(entry) :: x
    if (open(open_count)%type == t_none) return
    call pop(x)
    if (.not. is_value(x)) fits = .false.
    if (.not. fits) return
    x%type = open(open_count)%type
    call copy(x, open(open_count)%result)
    call release(x)
  end subroutine leave_result

  ! ------ Entries

  subroutine push(x)
    type(entry), intent(in) :: x
    integer :: i
    depth = depth + 1
    stack(depth) = x
    do i = x%register, x%register + held(x) - 1
      uses(i) = uses(i) + 1
    end do
  end subroutine push

  subroutine push_new(type, register)                ! its registers were taken for it
    integer, intent(in) :: type, register
    depth = depth + 1
    stack(depth) = entry(e_lanes, type, register, 0, 0_int64)
  end subroutine push_new

  subroutine pop(x)                                  ! its registers stay in use until release
    type(entry), intent(out) :: x
    if (depth == 0) then
      fits = .false.
      return
    end if
    x = stack(depth)
    depth = depth - 1
  end subroutine pop

  subroutine release(x)
    type(entry), intent(in) :: x
    call give_back(held(x), x%register)
  end subroutine release

  function held(x) result(count)                     ! registers
    type(entry), intent(in) :: x
    integer :: count
    count = 0
    if (x%kind == e_one) count = 1
    if (x%kind == e_lanes) count = registers_of(x%type)
  end function held

  function is_value(x) result(answer)
    type(entry), intent(in) :: x
    logical :: answer
    answer = x%kind /= e_parameter .and. x%kind /= e_place
  end function is_value

  function is_short(x) result(answer)                ! a number that can stand in an instruction with two operands
    type(entry), intent(in) :: x
    logical :: answer
    answer = type_bytes(x%type) == 4 .or. x%n == with_sign(x%n)
    if (x%type == t_u64 .and. x%n < 0) answer = .false.
  end function is_short

  function operand(x, form) result(o)
    type(entry), intent(in) :: x
    integer, intent(in) :: form
    type(eu_operand) :: o
    select case (x%kind)
    case (e_number)
      o = number(x%n, form)
      if (form == eu_q) o%type = eu_d                ! the EU gives it 64 bits
      if (form == eu_uq) o%type = eu_ud
    case (e_one)
      o = one_at(x%register, x%byte, form)
    case default
      o = lanes_at(x%register, form)
    end select
  end function operand

  subroutine put_in_register(x)                      ! a number, once for all lanes
    type(entry), intent(inout) :: x
    integer :: register
    call take(1, register)
    call add(eu_mov, lanes_at(register, eu_form(x%type)), number(x%n, eu_form(x%type)))
    call only_once()
    x = entry(e_one, x%type, register, 0, 0_int64)
  end subroutine put_in_register

  subroutine copy(x, register)                       ! bit by bit, only in the lanes that are on
    type(entry), intent(in) :: x
    integer, intent(in) :: register
    type(eu_operand) :: from
    integer :: form
    form = eu_ud
    if (type_bytes(x%type) == 8) form = eu_uq
    from = operand(x, form)
    if (x%kind == e_number) from = number(x%n, form)
    call add(eu_mov, lanes_at(register, form), from)
  end subroutine copy

  subroutine move_away(x)
    type(entry), intent(inout) :: x
    integer :: register
    call take(held(x), register)
    call copy(x, register)
    call release(x)
    x%register = register
  end subroutine move_away

  subroutine keep_from(register)                     ! a store will change it
    integer, intent(in) :: register
    integer :: i
    do i = 1, depth
      if (stack(i)%kind == e_lanes .and. stack(i)%register == register) call move_away(stack(i))
    end do
  end subroutine keep_from

  subroutine find_place(byte, type, register)        ! places of different sizes must not share a byte
    integer(int64), intent(in) :: byte
    integer, intent(in) :: type
    integer, intent(out) :: register
    integer :: i
    register = 0
    do i = 1, place_count
      if (byte >= place_byte(i) + place_size(i) .or. byte + type_bytes(type) <= place_byte(i)) cycle
      if (byte /= place_byte(i) .or. type_bytes(type) /= place_size(i)) fits = .false.
      register = place_register(i)
    end do
    if (register > 0) return
    call take(registers_of(type), register)
    if (.not. has_room) return
    place_count = place_count + 1
    place_byte(place_count) = byte
    place_size(place_count) = type_bytes(type)
    place_register(place_count) = register
  end subroutine find_place

  ! ------ Registers

  subroutine take(count, register)                   ! one behind the other
    integer, intent(in) :: count
    integer, intent(out) :: register
    integer :: i, free
    free = 0
    register = 1
    do i = 1, last_register
      free = free + 1
      if (uses(i) > 0) free = 0
      if (free < count) cycle
      register = i - count + 1
      uses(register:i) = 1
      return
    end do
    has_room = .false.
  end subroutine take

  subroutine give_back(count, register)
    integer, intent(in) :: count, register
    integer :: i
    do i = register, register + count - 1
      uses(i) = uses(i) - 1
    end do
  end subroutine give_back

  function registers_of(type) result(count)          ! for eight lanes
    integer, intent(in) :: type
    integer :: count
    count = type_bytes(type)/4
  end function registers_of

  ! ------ Types and conditions

  function is_known(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    answer = type == t_i32 .or. type == t_u32 .or. type == t_i64 .or. type == t_u64 .or. type == t_f32
  end function is_known

  function eu_form(type) result(form)
    integer, intent(in) :: type
    integer :: form
    select case (type)
    case (t_i32)
      form = eu_d
    case (t_u32)
      form = eu_ud
    case (t_i64)
      form = eu_q
    case (t_u64)
      form = eu_uq
    case default
      form = eu_f
    end select
  end function eu_form

  function signed_form(type) result(form)
    integer, intent(in) :: type
    integer :: form
    form = eu_form(type)
    if (type == t_u32) form = eu_d
    if (type == t_u64) form = eu_q
  end function signed_form

  function opposite(n, type) result(r)
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    integer(int64) :: r
    if (type == t_f32) then
      r = ieor(n, ishft(1_int64, 31))
    else
      r = -n
    end if
  end function opposite

  function with_sign(n) result(r)                    ! the lowest 32 bits as a signed number
    integer(int64), intent(in) :: n
    integer(int64) :: r
    r = shifta(ishft(n, 32), 32)
  end function with_sign

  function condition_of(code) result(condition)
    integer, intent(in) :: code
    integer :: condition
    select case (code)
    case (o_equal)
      condition = when_equal
    case (o_not_equal)
      condition = when_not_equal
    case (o_less)
      condition = when_less
    case (o_less_equal)
      condition = when_less_equal
    case (o_greater)
      condition = when_greater
    case default
      condition = when_greater_equal
    end select
  end function condition_of

  function mirrored(condition) result(other)         ! with the operands exchanged
    integer, intent(in) :: condition
    integer :: other
    select case (condition)
    case (when_less)
      other = when_greater
    case (when_less_equal)
      other = when_greater_equal
    case (when_greater)
      other = when_less
    case (when_greater_equal)
      other = when_less_equal
    case default
      other = condition
    end select
  end function mirrored

  function is_commutative(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code == o_add .or. code == o_multiply .or. code == o_and .or. code == o_or .or. code == o_xor
  end function is_commutative

  subroutine swap(x, y)
    type(entry), intent(inout) :: x, y
    type(entry) :: other
    other = x
    x = y
    y = other
  end subroutine swap

  ! ------ Instructions

  subroutine add(code, to, x, y)
    integer, intent(in) :: code
    type(eu_operand), intent(in) :: to, x
    type(eu_operand), intent(in), optional :: y
    type(eu_instruction), allocatable :: larger(:)
    if (made_count == size(made)) then
      allocate (larger(2*made_count))
      larger(1:made_count) = made
      call move_alloc(larger, made)
    end if
    made_count = made_count + 1
    made(made_count) = eu_instruction(code=code, to=to, x=x)
    if (present(y)) made(made_count)%y = y
  end subroutine add

  subroutine only_once()                             ! the last instruction: one number, whatever lanes are on
    made(made_count)%lanes = 1
    made(made_count)%for_all = .true.
  end subroutine only_once

  subroutine send(to, from, unit, message)
    type(eu_operand), intent(in) :: to
    integer, intent(in) :: from, unit, message
    call add(eu_send, to, one_at(from, 0, eu_ud))
    made(made_count)%unit = unit
    made(made_count)%message = message
  end subroutine send

end module eu_code
