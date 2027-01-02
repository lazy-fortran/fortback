! A kernel as machine code for NVIDIA cards, see docs/nv.md: one round in each thread. The same for the programs that calculate
! the corners of triangles and the colours of points. In front of these stands a header of 128 bytes for the card.
!
! The operations are read twice. The first time shows which variables there are and how long each one is needed, the second time
! makes the instructions. As for Intel, the stack keeps what a value is, and an instruction is only made when a value is needed.
module nv_code
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, put_byte_to
  use ir
  use nv_instructions
  use nv_waits, only: set_waits
  implicit none
  private
  public :: header_bytes, write_nv_kernel, no_problem, too_many_values, first_parameter, threads_of_a_group

  integer, parameter :: no_problem = 0, too_many_values = -1
  integer, parameter :: first_parameter = 16         ! its byte in table 0 of constants. Bytes 0, 4, 8: the first rounds of this start
  integer, parameter :: threads_of_a_group = 32
  integer, parameter :: header_bytes = 128           ! in front of a program for corners or points

  ! What stands on the stack. e_register: a register, or two for 64 bits, and then n is still to be added. e_constant: n is its
  ! byte in table 0. e_condition: a predicate. e_parameter, e_place: the address of byte n of the parameters, of the local memory
  integer, parameter :: e_number = 1, e_register = 2, e_constant = 3, e_condition = 4, e_parameter = 5, e_place = 6

  type :: entry
    integer :: kind = e_number
    integer :: type = t_i32
    integer :: register = 0
    integer(int64) :: n = 0
    logical :: is_negated = .false., is_absolute = .false.             ! f32. is_negated: also an e_condition, then its opposite
  end type entry

  type :: variable                                   ! in the local memory, and for us one or two registers
    integer(int64) :: byte
    integer :: type
    integer :: register                              ! 0: none at this moment
    integer :: first, last                           ! operations
  end type variable

  type :: region                                     ! block, loop or if that is not yet at its end
    integer :: code
    integer :: start                                 ! label of a loop
    integer :: middle                                ! of an if: label of the part behind else, 0 once it stands
    integer :: finish                                ! label of its end
    integer :: meeting                               ! number of the barrier where its threads meet again, or none
    integer :: type, result                          ! value that both parts leave, and its register
  end type region

  integer, parameter :: registers_of_the_card = 2, least_registers = 4                ! the card keeps two for itself
  integer, parameter :: most_registers = 253, last_predicate = 5, most_regions = 64, most_meetings = 16, nowhere = -1
  integer(int64), parameter :: largest_offset = 8388607, minus_zero = ishft(1_int64, 31)
  integer, parameter :: and_table = 192, or_table = 252, xor_table = 60

  type(entry), allocatable :: stack(:)
  integer :: depth
  type(region) :: open(most_regions)
  integer :: open_count, meeting_count
  integer :: uses(0:no_register)                     ! how many entries need a register
  integer :: predicate_uses(0:last_predicate)
  integer :: register_count                          ! the highest one in use, and one more
  type(variable), allocatable :: variables(:)
  integer :: variable_count
  type(nv_instruction), allocatable :: made(:)
  integer :: made_count
  integer, allocatable :: label_at(:)                ! the instruction behind it
  integer :: label_count
  integer :: round_register, here
  logical :: fits, has_room, is_quick, only_looks

  ! Attributes of a corner, in bytes. Number n that one stage gives to the next one stands at first_attribute + 4*n
  integer, parameter :: place_attribute = 112, first_attribute = 128, copy_attribute = 760, corner_attribute = 764
  integer, parameter :: most_attributes = 128, most_colours = 4
  integer, parameter :: of_kernel = 0, of_corner = 1, of_point = 2
  integer :: stage, inverse_w                        ! inverse_w: register of 1/(1/w), nowhere without an input that needs it
  logical :: header(0:8*header_bytes - 1)
  logical :: is_flat(0:most_attributes - 1), is_smooth(0:most_attributes - 1)            ! inputs of a point

contains

  ! first: o_procedure, last: o_end_procedure. problem: the operation that has no machine code here, or one of the two above.
  ! registers: how many each thread needs
  subroutine write_nv_kernel(list, first, last, code, registers, problem)
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    type(buffer), intent(inout) :: code
    integer, intent(out) :: registers, problem
    if (allocated(variables)) deallocate (variables)
    allocate (variables(64))
    variable_count = 0
    only_looks = .true.
    call read_operations(list, first, last, problem)
    registers = 0
    if (problem /= no_problem) return
    call keep_through_loops(list, first, last)
    only_looks = .false.
    call read_operations(list, first, last, problem)
    if (problem /= no_problem) return
    registers = max(least_registers, register_count + registers_of_the_card)
    if (stage /= of_kernel) call write_header(code)
    call write_bytes(code)
  end subroutine write_nv_kernel

  subroutine read_operations(list, first, last, problem)
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    integer, intent(out) :: problem
    integer :: next
    if (allocated(stack)) deallocate (stack, made, label_at)
    allocate (stack(last - first + 1), made(200), label_at(2*(last - first) + 2))
    depth = 0
    open_count = 0
    meeting_count = 0
    made_count = 0
    label_count = 0
    register_count = 0
    uses = 0
    uses(no_register) = 1
    predicate_uses = 0
    variables(:variable_count)%register = nowhere
    fits = .true.
    has_room = .true.
    is_quick = .false.
    problem = no_problem
    call start_kernel(list, first, last)
    do here = first + 1, last - 1
      if (.not. only_looks) call begin_variables()
      next = here + 1
      do while (is_remark(list%op(next)%code))
        next = next + 1
      end do
      if (.not. is_remark(list%op(here)%code)) call translate(list, list%op(here), list%op(next)%code)
      if (.not. only_looks) call end_variables()
      if (.not. fits) problem = here
      if (.not. has_room .and. .not. only_looks) problem = too_many_values
      if (problem /= no_problem) return
    end do
    if (open_count > 0) problem = last               ! a region without its end
    call add(leave_program())
  end subroutine read_operations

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
    integer :: i, group, start, colour
    logical :: counts
    counts = .false.
    stage = of_kernel
    do i = first, last
      if (list%op(i)%code == o_round .and. list%op(i)%n == 0) counts = .true.
      if (list%op(i)%code == o_stage) stage = int(max(-1_int64, min(list%op(i)%n, 99_int64)))
    end do
    header = .false.
    is_flat = .false.
    is_smooth = .false.
    inverse_w = nowhere
    if (stage == of_point) then                      ! the card takes the colours from the first registers
      do i = 1, most_colours
        call take(1, colour)
      end do
      if (any(list%op(first:last)%code == o_input .and. list%op(first:last)%n >= 0)) then
        call take(1, inverse_w)
        call add(interpolate(inverse_w, place_attribute + 12, .false.))
        call add(real_function(inverse_w, register(inverse_w), f_reciprocal))
      end if
    end if
    if (stage /= of_kernel) counts = .false.
    round_register = nowhere
    if (.not. counts) return
    call take(1, round_register)
    call take(1, group)
    call add(special_number(round_register, s_thread))
    call add(special_number(group, s_group))
    call add(whole_product(round_register, register(group), number(int(threads_of_a_group, int64)), register(round_register)))
    call take(1, start)
    call add(load_constant(start, 0, 0, 4))
    call add(whole_sum(round_register, register(round_register), register(start), register(no_register)))
    call give_back(1, group)
    call give_back(1, start)
  end subroutine start_kernel

  ! ------ Variables

  ! A variable that is used within a loop keeps its register from the start of the outermost one to its end
  subroutine keep_through_loops(list, first, last)
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    integer :: i, k, start, level
    logical :: is_loop(most_regions)
    start = 0
    level = 0
    do i = first, last
      select case (list%op(i)%code)
      case (o_block, o_loop, o_if)
        level = level + 1
        is_loop(level) = list%op(i)%code == o_loop
        if (is_loop(level) .and. start == 0) start = i
      case (o_end)
        if (is_loop(level) .and. .not. any(is_loop(:level - 1))) then
          do k = 1, variable_count
            if (variables(k)%last < start .or. variables(k)%first > i) cycle
            variables(k)%first = min(variables(k)%first, start)
            variables(k)%last = max(variables(k)%last, i)
          end do
          start = 0
        end if
        level = level - 1
      end select
    end do
  end subroutine keep_through_loops

  subroutine begin_variables()
    integer :: k
    do k = 1, variable_count
      if (variables(k)%first == here) call take(registers_of(variables(k)%type), variables(k)%register)
    end do
  end subroutine begin_variables

  subroutine end_variables()
    integer :: k
    do k = 1, variable_count
      if (variables(k)%last == here) call give_back(registers_of(variables(k)%type), variables(k)%register)
    end do
  end subroutine end_variables

  subroutine find_variable(byte, type, register)     ! variables of different sizes must not share a byte
    integer(int64), intent(in) :: byte
    integer, intent(in) :: type
    integer, intent(out) :: register
    type(variable), allocatable :: larger(:)
    integer :: i
    register = nowhere
    do i = 1, variable_count
      if (byte >= variables(i)%byte + type_bytes(variables(i)%type) .or. byte + type_bytes(type) <= variables(i)%byte) cycle
      if (byte /= variables(i)%byte .or. type_bytes(type) /= type_bytes(variables(i)%type)) fits = .false.
      register = variables(i)%register
      variables(i)%last = max(variables(i)%last, here)
      if (.not. only_looks .or. .not. fits) return
      if (register == nowhere) exit
      return
    end do
    if (only_looks .and. register == nowhere) then
      call take(registers_of(type), register)
      if (variable_count == size(variables)) then
        allocate (larger(2*variable_count))
        larger(:variable_count) = variables
        call move_alloc(larger, variables)
      end if
      variable_count = variable_count + 1
      variables(variable_count) = variable(byte, type, register, here, here)
    end if
  end subroutine find_variable

  ! ------ Operations

  subroutine translate(list, op, next)
    type(code_list), intent(in) :: list
    type(operation), intent(in) :: op
    integer, intent(in) :: next                      ! code of the operation behind it
    type(entry) :: x, y, z
    logical :: was_quick
    was_quick = is_quick
    is_quick = .false.
    select case (op%code)
    case (o_quick)
      is_quick = .true.
    case (o_constant)
      call push(entry(e_number, op%type, 0, op%n))
      if (.not. is_known(op%type)) fits = .false.
    case (o_stage)
      if (op%n /= of_corner .and. op%n /= of_point) fits = .false.
    case (o_round)
      if (op%n < 0 .or. op%n > 2 .or. (stage == of_corner .and. op%n == 2) .or. stage == of_point) fits = .false.
      if (.not. fits) return
      if (stage == of_corner) then
        call read_number(merge(corner_attribute, copy_attribute, op%n == 0), t_i32)
      else if (op%n == 0) then
        call push(entry(e_register, t_i32, round_register, 0_int64))
      else
        call push_group(int(op%n))
      end if
    case (o_input, o_flat_input)
      call take_input(op%type, op%n, op%code == o_flat_input)
    case (o_output)
      call give_output(op%type, op%n)
    case (o_sample)
      call sample(op%n)
    case (o_parameter)
      call push(entry(e_parameter, t_u64, 0, 8*op%n))
    case (o_local)
      call push(entry(e_place, t_u64, 0, op%n))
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
    case (o_add, o_subtract, o_multiply, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_divide, o_smaller, o_larger)
      call pop(y)
      call pop(x)
      if (op%code == o_add .and. (x%kind == e_place .or. x%kind == e_parameter) .and. y%kind == e_number) then
        x%n = x%n + y%n
        call push(x)
        return
      end if
      if (.not. is_known(op%type) .or. .not. is_value(x) .or. .not. is_value(y)) fits = .false.
      if (.not. fits) return
      if (op%type == t_f32) then
        call calculate_real(op%code, x, y, was_quick)
      else if (type_bytes(op%type) == 8) then
        call calculate_wide(op%code, op%type, x, y)
      else
        call calculate_whole(op%code, op%type, x, y)
      end if
    case (o_negate, o_absolute, o_round_down, o_square_root)
      call pop(x)
      call change(op%code, op%type, x, was_quick)
    case (o_choose)
      call pop(z)
      call pop(y)
      call pop(x)
      call choose(op%type, x, y, z)
    case (o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal)
      call pop(y)
      call pop(x)
      call compare(op%code, op%type, x, y)
    case (o_convert)
      call pop(x)
      call convert(op%a, op%type, x)
    case (o_block, o_loop)
      call start_region(list, op%code)
    case (o_if)
      call start_branch(list, op%type)
    case (o_else)
      call other_part()
    case (o_end)
      call end_region()
    case (o_branch)
      call leave_region(int(op%n))
    case (o_branch_if)
      call leave_region_if(int(op%n))
    case (o_return)
      if (op%type /= t_none) fits = .false.
      if (next /= o_end_procedure) call add(leave_program())
    case default
      fits = .false.
    end select
  end subroutine translate

  subroutine push_group(direction)
    integer, intent(in) :: direction
    integer :: to, start
    call take(1, to)
    call take(1, start)
    call add(special_number(to, s_group + direction))
    call add(load_constant(start, 0, 4*direction, 4))
    call add(whole_sum(to, register(to), register(start), register(no_register)))
    call give_back(1, start)
    call push_new(t_i32, to)
  end subroutine push_group

  subroutine read_number(byte, type)                 ! an attribute of this corner
    integer, intent(in) :: byte, type
    integer :: to
    call take(1, to)
    call add(read_attribute(to, byte))
    if (byte < first_attribute) then
      header(160 + byte/4) = .true.
    else if (byte < first_attribute + 4*most_attributes) then
      header(192 + (byte - first_attribute)/4) = .true.
    else
      header(336 + (byte - 704)/4) = .true.
    end if
    call push_new(type, to)
  end subroutine read_number

  subroutine take_input(type, n, flat)               ! number n of the stage before, or the place of a point for n = -4 to -1
    integer, intent(in) :: type
    integer(int64), intent(in) :: n
    logical, intent(in) :: flat
    integer :: to, k
    if (.not. is_known(type) .or. n < -4 .or. n >= most_attributes .or. stage == of_kernel) fits = .false.
    if (stage == of_corner .and. (n < 0 .or. flat)) fits = .false.
    if (stage == of_point .and. .not. flat .and. type /= t_f32) fits = .false.
    if (n < 0 .and. flat) fits = .false.
    if (.not. fits) return
    if (type_bytes(type) /= 4) fits = .false.
    if (.not. fits) return
    k = int(n)
    if (stage == of_corner) then
      call read_number(first_attribute + 4*k, type)
      return
    end if
    call take(1, to)
    if (k < 0) then
      call add(interpolate(to, first_attribute + 4*k, .false.))
      header(160 + first_attribute/4 + k) = .true.
    else
      call add(interpolate(to, first_attribute + 4*k, flat))
      if (flat) is_flat(k) = .true.
      if (.not. flat) is_smooth(k) = .true.
      if (is_flat(k) .and. is_smooth(k)) fits = .false.
      header(192 + 2*k) = flat
      header(193 + 2*k) = .not. flat
      if (.not. flat) call add(real_product(to, register(to), register(inverse_w), to_zero))
    end if
    call push_new(type, to)
  end subroutine take_input

  subroutine give_output(type, n)                    ! number n for the next stage, or the place of a corner for n = -4 to -1
    integer, intent(in) :: type
    integer(int64), intent(in) :: n
    type(entry) :: x
    integer :: k
    call pop(x)
    if (.not. is_known(type) .or. .not. is_value(x) .or. n < -4 .or. n >= most_attributes .or. stage == of_kernel) fits = .false.
    if (stage == of_point .and. (n < 0 .or. n >= most_colours)) fits = .false.
    if (.not. fits) return
    if (type_bytes(type) /= 4) fits = .false.
    if (.not. fits) return
    x%type = type
    k = int(n)
    if (stage == of_point) then
      call copy(x, k)
      header(576 + k) = .true.
    else
      call put_in_register(x)
      call add(write_attribute(x%register, first_attribute + 4*k))
      if (k < 0) header(400 + first_attribute/4 + k) = .true.
      if (k >= 0) header(432 + k) = .true.
    end if
    call release(x)
  end subroutine give_output

  subroutine sample(byte)                            ! four numbers go to the local memory
    integer(int64), intent(in) :: byte
    type(entry) :: x, y, handle
    integer :: place, result, to, k
    call pop(handle)
    call pop(y)
    call pop(x)
    if (stage /= of_point .or. .not. is_value(x) .or. .not. is_value(y) .or. .not. is_value(handle)) fits = .false.
    if (.not. fits) return
    call put_in_register(handle)
    call take(2, place)
    call copy(x, place)
    call copy(y, place + 1)
    call release(x)
    call release(y)
    call take(4, result)
    call add(sample_image(result, place, handle%register))
    call release(handle)
    call give_back(2, place)
    do k = 0, 3
      call find_variable(byte + 4*k, t_f32, to)
      call keep_from(to, 1)
      call add(move(to, register(result + k)))
    end do
    call give_back(4, result)
  end subroutine sample

  subroutine load(type)
    integer, intent(in) :: type
    type(entry) :: address
    integer :: to
    call pop(address)
    if (.not. is_known(type)) fits = .false.
    if (.not. fits) return
    select case (address%kind)
    case (e_parameter)
      if (mod(address%n, int(type_bytes(type), int64)) /= 0) fits = .false.
      call push(entry(e_constant, type, 0, first_parameter + address%n))
    case (e_place)
      call find_variable(address%n, type, to)
      call push(entry(e_register, type, to, 0_int64))
    case default
      call make_address(address)
      call take(registers_of(type), to)
      call add(load_memory(to, address%register, int(address%n), type_bytes(type)))
      header(26) = .true.
      call release(address)
      call push_new(type, to)
    end select
  end subroutine load

  subroutine store(type, stays)
    integer, intent(in) :: type
    logical, intent(in) :: stays                     ! the value stays on the stack
    type(entry) :: address, x
    integer :: to
    call pop(x)
    call pop(address)
    if (.not. is_known(type) .or. .not. is_value(x) .or. address%kind == e_parameter) fits = .false.
    if (.not. fits) return
    x%type = type
    if (address%kind == e_place) then
      call find_variable(address%n, type, to)
      if (.not. only_looks .and. starts_here(address%n) .and. is_free_result(x)) then
        call give_back(registers_of(type), to)       ! the variable takes the register of the result
        call rename_variable(address%n, x%register)
        uses(x%register:x%register + registers_of(type) - 1) = uses(x%register:x%register + registers_of(type) - 1) + 1
      else
        call keep_from(to, registers_of(type))
        call copy(x, to)
      end if
    else
      call make_address(address)
      header(16) = .true.
      header(26) = .true.
      if (x%kind == e_number .and. x%n == 0) then
        call add(store_memory(no_register, address%register, int(address%n), type_bytes(type)))
      else
        call put_in_register(x)
        call add(store_memory(x%register, address%register, int(address%n), type_bytes(type)))
      end if
    end if
    if (stays) call push(x)
    call release(x)
    call release(address)
  end subroutine store

  function starts_here(byte) result(answer)          ! the variable at this byte has no number yet
    integer(int64), intent(in) :: byte
    logical :: answer
    integer :: k
    answer = .false.
    do k = 1, variable_count
      if (variables(k)%byte == byte) answer = variables(k)%first == here
    end do
  end function starts_here

  subroutine rename_variable(byte, register)
    integer(int64), intent(in) :: byte
    integer, intent(in) :: register
    integer :: k
    do k = 1, variable_count
      if (variables(k)%byte == byte) variables(k)%register = register
    end do
  end subroutine rename_variable

  function is_free_result(x) result(answer)          ! a register that only this entry needs, with nothing left to be done
    type(entry), intent(in) :: x
    logical :: answer
    answer = x%kind == e_register .and. x%n == 0 .and. .not. x%is_negated .and. .not. x%is_absolute
    if (answer) answer = all(uses(x%register:x%register + held(x) - 1) == 1)
  end function is_free_result

  subroutine calculate_whole(code, type, first, second)
    integer, intent(in) :: code, type
    type(entry), intent(in) :: first, second
    type(entry) :: x, y
    type(nv_operand) :: zero
    integer :: to
    x = first
    y = second
    zero = register(no_register)
    if (code == o_subtract .and. y%kind == e_number) y%n = -y%n
    if (is_commutative(code) .and. x%kind /= e_register) call swap(x, y)
    call put_in_register(x)
    if (code == o_subtract .and. y%kind == e_condition) call put_in_register(y)
    call make_simple(y)
    call take(1, to)
    select case (code)
    case (o_add)
      call add(whole_sum(to, register(x%register), operand(y, 1), zero))
    case (o_subtract)
      if (y%kind == e_number) then
        call add(whole_sum(to, register(x%register), operand(y, 1), zero))
      else
        call add(whole_sum(to, register(x%register), negated(operand(y, 1)), zero))
      end if
    case (o_multiply)
      call add(whole_product(to, register(x%register), operand(y, 1), zero))
    case (o_and)
      call add(bits_together(to, register(x%register), operand(y, 1), and_table))
    case (o_or)
      call add(bits_together(to, register(x%register), operand(y, 1), or_table))
    case (o_xor)
      call add(bits_together(to, register(x%register), operand(y, 1), xor_table))
    case (o_shift_left)
      call add(shift(to, register(x%register), operand(y, 1), zero, .false., .false., .false., .false.))
    case (o_shift_right)
      call add(shift(to, zero, operand(y, 1), register(x%register), .true., type_is_signed(type), .false., .true.))
    case default
      fits = .false.
    end select
    call release(x)
    call release(y)
    call push_new(type, to)
  end subroutine calculate_whole

  subroutine calculate_wide(code, type, first, second)                 ! numbers with 64 bits, which are mostly addresses
    integer, intent(in) :: code, type
    type(entry), intent(in) :: first, second
    type(entry) :: x, y
    type(nv_operand) :: zero
    integer :: to, carry, table, half, action
    integer(int64) :: n
    x = first
    y = second
    zero = register(no_register)
    if (is_commutative(code) .and. x%kind == e_number) call swap(x, y)
    if ((code == o_add .or. code == o_subtract) .and. y%kind == e_number) then
      n = y%n
      if (code == o_subtract) n = -n
      if (x%kind == e_constant) call put_in_register(x)
      if (abs(n) <= largest_offset .and. abs(x%n + n) <= largest_offset) then
        x%type = type
        x%n = x%n + n
        call push(x)
        call release(x)
        return
      end if
    end if
    action = code
    if (code == o_multiply .and. y%kind == e_number) then
      if (popcnt(y%n) == 1) then
        action = o_shift_left
        y%n = trailz(y%n)
      end if
    end if
    call put_in_register(x)
    call make_simple(y)
    if (y%kind == e_register) call put_in_register(y)
    call take(2, to)
    select case (action)
    case (o_add, o_subtract)
      call take_predicate(carry)
      if (code == o_add) then
        call add(whole_sum(to, register(x%register), operand(y, 1), zero, carry))
        call add(whole_sum_go_on(to + 1, register(x%register + 1), operand(y, 2), carry))
      else
        if (y%kind == e_number) call put_in_register(y)
        call add(whole_sum(to, register(x%register), negated(operand(y, 1)), zero, carry))
        call add(whole_sum_go_on(to + 1, register(x%register + 1), negated(operand(y, 2)), carry))
      end if
      call give_predicate_back(carry)
    case (o_multiply)                                ! the lowest 64 bits do not depend on the signs
      call add(whole_product_wide(to, register(x%register), operand(y, 1)))
      call add(whole_product(to + 1, register(x%register), operand(y, 2), register(to + 1)))
      call add(whole_product(to + 1, register(x%register + 1), operand(y, 1), register(to + 1)))
    case (o_and, o_or, o_xor)
      table = and_table
      if (code == o_or) table = or_table
      if (code == o_xor) table = xor_table
      do half = 1, 2
        call add(bits_together(to + half - 1, register(x%register + half - 1), operand(y, half), table))
      end do
    case (o_shift_left)
      call add(shift(to, register(x%register), operand(y, 1), zero, .false., .false., .true., .false.))
      call add(shift(to + 1, register(x%register), operand(y, 1), register(x%register + 1), .false., .false., .true., .true.))
    case (o_shift_right)
      call add(shift(to, register(x%register), operand(y, 1), register(x%register + 1), .true., type_is_signed(type), .true., &
                     .false.))
      call add(shift(to + 1, zero, operand(y, 1), register(x%register + 1), .true., type_is_signed(type), .true., .true.))
    case default
      fits = .false.
    end select
    call release(x)
    call release(y)
    call push_new(type, to)
  end subroutine calculate_wide

  subroutine calculate_real(code, first, second, is_approximate)
    integer, intent(in) :: code
    type(entry), intent(in) :: first, second
    logical, intent(in) :: is_approximate            ! the last bits may differ
    type(entry) :: x, y
    integer :: to
    x = first
    y = second
    if (code == o_subtract) call turn_sign(y)
    if (code == o_divide) then
      if (.not. is_approximate) fits = .false.
      call make_simple(y)
      call take(1, to)
      call add(real_function(to, operand(y, 1), f_reciprocal))
      call release(y)
      y = entry(e_register, t_f32, to, 0_int64)
    end if
    call make_simple(x)
    call make_simple(y)
    if (x%kind /= e_register) call swap(x, y)
    if (x%kind /= e_register) call put_in_register(x)
    call take(1, to)
    select case (code)
    case (o_add, o_subtract)
      call add(real_sum(to, operand(x, 1), operand(y, 1)))
    case (o_multiply, o_divide)
      call add(real_product(to, operand(x, 1), operand(y, 1)))
    case (o_smaller, o_larger)
      call add(real_extreme(to, operand(x, 1), operand(y, 1), code == o_smaller))
    case default
      fits = .false.
    end select
    call release(x)
    call release(y)
    call push_new(t_f32, to)
  end subroutine calculate_real

  subroutine turn_sign(x)
    type(entry), intent(inout) :: x
    if (x%kind == e_number) then
      x%n = ieor(x%n, ishft(1_int64, 31))
    else
      x%is_negated = .not. x%is_negated
    end if
  end subroutine turn_sign

  subroutine change(code, type, x, is_approximate)
    integer, intent(in) :: code, type
    type(entry), intent(inout) :: x
    logical, intent(in) :: is_approximate
    integer :: to, carry
    if (.not. is_known(type) .or. .not. is_value(x)) fits = .false.
    if (.not. fits) return
    if (type == t_f32) then
      select case (code)
      case (o_negate)
        call turn_sign(x)
      case (o_absolute)
        if (x%kind == e_number) x%n = iand(x%n, int(z'7fffffff', int64))
        x%is_negated = .false.
        x%is_absolute = x%kind /= e_number
      case default
        if (code == o_square_root .and. .not. is_approximate) fits = .false.
        call make_simple(x)
        call take(1, to)
        if (code == o_round_down) call add(real_whole(to, operand(x, 1), downward))
        if (code == o_square_root) call add(real_function(to, operand(x, 1), f_root))
        call release(x)
        call push_new(t_f32, to)
        return
      end select
      call push(x)
      call release(x)
      return
    end if
    if (code /= o_negate) fits = .false.
    if (x%kind == e_number) then
      x%n = -x%n
      call push(x)
      return
    end if
    call put_in_register(x)
    call take(registers_of(type), to)
    if (type_bytes(type) == 8) then
      call take_predicate(carry)
      call add(whole_sum(to, register(no_register), negated(register(x%register)), register(no_register), carry))
      call add(whole_sum_go_on(to + 1, register(no_register), negated(register(x%register + 1)), carry))
      call give_predicate_back(carry)
    else
      call add(whole_sum(to, register(no_register), negated(register(x%register)), register(no_register)))
    end if
    call release(x)
    call push_new(type, to)
  end subroutine change

  subroutine choose(type, first, second, condition)  ! the first one if the condition is not 0
    integer, intent(in) :: type
    type(entry), intent(in) :: first, second, condition
    type(entry) :: x, y, z
    integer :: to, half
    x = first
    y = second
    z = condition
    if (.not. is_known(type) .or. .not. is_value(x) .or. .not. is_value(y) .or. .not. is_value(z)) fits = .false.
    if (.not. fits) return
    x%type = type
    y%type = type
    call put_in_predicate(z)
    call put_in_register(x)
    if (y%kind == e_condition .or. y%is_negated .or. y%is_absolute .or. type_bytes(type) == 8) call put_in_register(y)
    call take(registers_of(type), to)
    do half = 1, registers_of(type)
      call add(choice(to + half - 1, register(x%register + half - 1), operand(y, half), z%register, z%is_negated))
    end do
    call release(x)
    call release(y)
    call release(z)
    call push_new(type, to)
  end subroutine choose

  subroutine compare(code, type, first, second)
    integer, intent(in) :: code, type
    type(entry), intent(in) :: first, second
    type(entry) :: x, y
    integer :: condition, to, lower
    x = first
    y = second
    if (.not. is_known(type) .or. .not. is_value(x) .or. .not. is_value(y)) fits = .false.
    if (.not. fits) return
    condition = condition_of(code)
    if (x%kind == e_condition .and. y%kind == e_number .and. y%n == 0 .and. &
        (condition == when_equal .or. condition == when_not_equal)) then
      if (condition == when_equal) x%is_negated = .not. x%is_negated
      call push(x)
      call release(x)
      return
    end if
    if (x%kind /= e_register .and. y%kind == e_register) then
      call swap(x, y)
      condition = mirrored(condition)
    end if
    call make_simple(x)
    if (type /= t_f32 .or. x%kind /= e_register) call put_in_register(x)
    call make_simple(y)
    call take_predicate(to)
    if (type == t_f32) then
      call add(real_comparison(to, operand(x, 1), operand(y, 1), condition))
    else if (type_bytes(type) == 4) then
      call add(whole_comparison(to, register(x%register), operand(y, 1), condition, type_is_signed(type)))
    else
      if (y%kind == e_register) call put_in_register(y)
      call take_predicate(lower)
      call add(whole_comparison(lower, register(x%register), operand(y, 1), condition, .false.))
      call add(whole_comparison_go_on(to, register(x%register + 1), operand(y, 2), condition, type_is_signed(type), lower))
      call give_predicate_back(lower)
    end if
    call release(x)
    call release(y)
    depth = depth + 1
    stack(depth) = entry(e_condition, t_i32, to, 0_int64)
  end subroutine compare

  subroutine convert(before, after, x)
    integer, intent(in) :: before, after
    type(entry), intent(inout) :: x
    integer :: to
    if (.not. is_known(before) .or. .not. is_known(after) .or. .not. is_value(x)) fits = .false.
    if (type_is_real(before) .and. type_bytes(after) == 8) fits = .false.
    if (type_is_real(after) .and. type_bytes(before) == 8) fits = .false.
    if (.not. fits) return
    x%type = before
    if (type_is_real(before) .and. type_is_real(after)) then
      call push(x)
      call release(x)
      return
    end if
    if (type_is_real(before) .or. type_is_real(after)) then
      call make_simple(x)
      call take(1, to)
      if (type_is_real(after)) call add(real_from_whole(to, operand(x, 1), type_is_signed(before)))
      if (type_is_real(before)) call add(whole_from_real(to, operand(x, 1), type_is_signed(after)))
      call release(x)
      call push_new(after, to)
      return
    end if
    if (x%kind == e_number) then
      if (after == t_i32 .or. (before == t_i32 .and. type_bytes(after) == 8)) x%n = with_sign(x%n)
      if (after == t_u32 .or. (before == t_u32 .and. type_bytes(after) == 8)) x%n = iand(x%n, int(z'ffffffff', int64))
      x%type = after
      call push(x)
      return
    end if
    if (type_bytes(after) > type_bytes(before)) then
      call put_in_register(x)
      call take(2, to)
      call add(move(to, register(x%register)))
      if (type_is_signed(before)) then
        call add(shift(to + 1, register(no_register), number(31_int64), register(x%register), .true., .true., .false., .true.))
      else
        call add(move(to + 1, register(no_register)))
      end if
      call release(x)
      call push_new(after, to)
      return
    end if
    if (x%kind == e_register .and. type_bytes(before) == 8 .and. type_bytes(after) == 4 .and. x%n /= 0) call put_in_register(x)
    call push(entry(x%kind, after, x%register, x%n))  ! the lower half stands first
    call release(x)
  end subroutine convert

  ! ------ Regions. A jump needs nothing but its label. So that threads which have parted do the rest together again, they wait
  ! for each other at the end of each region that none of them leaves in another way

  subroutine start_region(list, code)
    type(code_list), intent(in) :: list
    integer, intent(in) :: code
    if (open_count == most_regions) fits = .false.
    if (.not. fits) return
    call keep_stack()
    open_count = open_count + 1
    open(open_count) = region(code, 0, 0, new_label(), nowhere, t_none, 0)
    if (code == o_block) call open_meeting(list)
    if (code == o_loop) then
      open(open_count)%start = new_label()
      call set_label(open(open_count)%start)
    end if
  end subroutine start_region

  subroutine start_branch(list, type)
    type(code_list), intent(in) :: list
    integer, intent(in) :: type
    type(entry) :: x
    integer :: result
    call pop(x)
    if (open_count == most_regions .or. .not. is_value(x)) fits = .false.
    if (type /= t_none) then
      if (.not. is_known(type)) fits = .false.
    end if
    if (.not. fits) return
    call put_in_predicate(x)
    call keep_stack()
    result = 0
    if (type /= t_none) call take(registers_of(type), result)
    open_count = open_count + 1
    open(open_count) = region(o_if, 0, new_label(), new_label(), nowhere, type, result)
    call open_meeting(list)
    call add(guarded(branch_to(open(open_count)%middle), x%register, .not. x%is_negated))
    call release(x)
  end subroutine start_branch

  subroutine open_meeting(list)
    type(code_list), intent(in) :: list
    if (meeting_count == most_meetings) return
    if (is_left_otherwise(list)) return
    open(open_count)%meeting = meeting_count
    meeting_count = meeting_count + 1
    call add(open_region(open(open_count)%meeting, open(open_count)%finish))
  end subroutine open_meeting

  function is_left_otherwise(list) result(answer)    ! a jump leads from the region that starts here to a place behind its end
    type(code_list), intent(in) :: list
    logical :: answer
    integer :: i, level
    answer = .false.
    level = 0
    do i = here, list%count
      select case (list%op(i)%code)
      case (o_block, o_loop, o_if)
        level = level + 1
      case (o_end)
        level = level - 1
      case (o_branch, o_branch_if)
        if (list%op(i)%n >= level) answer = .true.
      end select
      if (level == 0) exit
    end do
  end function is_left_otherwise

  subroutine other_part()
    if (open_count == 0) fits = .false.
    if (.not. fits) return
    if (open(open_count)%middle == 0) fits = .false.
    if (.not. fits) return
    call leave_result()
    call add(branch_to(open(open_count)%finish))
    call set_label(open(open_count)%middle)
    open(open_count)%middle = 0
  end subroutine other_part

  subroutine end_region()
    type(region) :: r
    if (open_count == 0) fits = .false.
    if (.not. fits) return
    r = open(open_count)
    call leave_result()
    if (r%middle > 0) call set_label(r%middle)
    call set_label(r%finish)
    if (r%meeting /= nowhere) then
      call add(close_region(r%meeting))
      meeting_count = meeting_count - 1
    end if
    open_count = open_count - 1
    if (r%type /= t_none) call push_new(r%type, r%result)
  end subroutine end_region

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

  function goal_of(levels) result(label)
    integer, intent(in) :: levels
    integer :: label
    label = 1
    if (levels < 0 .or. levels >= open_count) fits = .false.
    if (.not. fits) return
    label = open(open_count - levels)%finish
    if (open(open_count - levels)%code == o_loop) label = open(open_count - levels)%start
  end function goal_of

  subroutine leave_region(levels)
    integer, intent(in) :: levels
    call add(branch_to(goal_of(levels)))
  end subroutine leave_region

  subroutine leave_region_if(levels)
    integer, intent(in) :: levels
    type(entry) :: x
    call pop(x)
    if (.not. is_value(x)) fits = .false.
    if (.not. fits) return
    call put_in_predicate(x)
    call add(guarded(branch_to(goal_of(levels)), x%register, x%is_negated))
    call release(x)
  end subroutine leave_region_if

  subroutine keep_stack()                            ! a store in the region must not change what the stack holds
    integer :: i, k, first
    do i = 1, depth
      if (stack(i)%kind /= e_register) cycle
      do k = 1, variable_count
        first = variables(k)%register
        if (first == nowhere) cycle
        if (stack(i)%register >= first .and. stack(i)%register < first + registers_of(variables(k)%type)) then
          call move_away(stack(i))
          exit
        end if
      end do
    end do
  end subroutine keep_stack

  ! ------ Entries

  subroutine push(x)
    type(entry), intent(in) :: x
    integer :: i
    depth = depth + 1
    stack(depth) = x
    if (x%kind == e_condition) predicate_uses(x%register) = predicate_uses(x%register) + 1
    do i = x%register, x%register + held(x) - 1
      uses(i) = uses(i) + 1
    end do
  end subroutine push

  subroutine push_new(type, register)                ! its registers were taken for it
    integer, intent(in) :: type, register
    depth = depth + 1
    stack(depth) = entry(e_register, type, register, 0_int64)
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
    if (x%kind == e_condition) call give_predicate_back(x%register)
    call give_back(held(x), x%register)
  end subroutine release

  function held(x) result(count)                     ! registers
    type(entry), intent(in) :: x
    integer :: count
    count = 0
    if (x%kind == e_register) count = registers_of(x%type)
  end function held

  function is_value(x) result(answer)
    type(entry), intent(in) :: x
    logical :: answer
    answer = x%kind /= e_parameter .and. x%kind /= e_place
  end function is_value

  function operand(x, half) result(o)                ! half: 2 for the upper 32 bits
    type(entry), intent(in) :: x
    integer, intent(in) :: half
    type(nv_operand) :: o
    select case (x%kind)
    case (e_number)
      o = number(ishft(x%n, -32*(half - 1)))
    case default
      o = register(x%register + half - 1)
    end select
    o%is_negated = x%is_negated
    o%is_absolute = x%is_absolute
  end function operand

  subroutine make_simple(x)                          ! what an instruction can name as its second operand
    type(entry), intent(inout) :: x
    logical :: is_negated, is_absolute
    if (x%kind == e_condition) call put_in_register(x)
    if (x%kind /= e_constant) return
    is_negated = x%is_negated
    is_absolute = x%is_absolute
    x%is_negated = .false.
    x%is_absolute = .false.
    call put_in_register(x)
    x%is_negated = is_negated
    x%is_absolute = is_absolute
  end subroutine make_simple

  subroutine put_in_register(x)                      ! as it is, without a sign or a sum to be done
    type(entry), intent(inout) :: x
    integer :: to
    if (x%kind == e_register .and. x%n == 0 .and. .not. x%is_negated .and. .not. x%is_absolute) return
    call take(registers_of(x%type), to)
    call copy(x, to)
    call release(x)
    x = entry(e_register, x%type, to, 0_int64)
  end subroutine put_in_register

  subroutine put_in_predicate(x)
    type(entry), intent(inout) :: x
    integer :: to
    if (x%kind == e_condition) return
    call put_in_register(x)
    call take_predicate(to)
    call add(whole_comparison(to, register(x%register), register(no_register), when_not_equal, .true.))
    call release(x)
    x = entry(e_condition, t_i32, to, 0_int64)
  end subroutine put_in_predicate

  subroutine make_address(x)                         ! a pair of registers and a distance
    type(entry), intent(inout) :: x
    if (x%kind /= e_register) call put_in_register(x)
  end subroutine make_address

  subroutine copy(x, to)
    type(entry), intent(in) :: x
    integer, intent(in) :: to
    integer :: half, carry
    if (x%kind == e_condition) then
      call add(choice_of_numbers(to, x%register, x%is_negated))
    else if (x%kind == e_constant) then
      call add(load_constant(to, 0, int(x%n), type_bytes(x%type)))
      if (x%is_negated .or. x%is_absolute) call add(real_sum(to, with_signs(register(to), x), number(minus_zero)))
    else if (x%is_negated .or. x%is_absolute) then   ! adding -0 keeps every number
      call add(real_sum(to, operand(x, 1), number(minus_zero)))
    else if (x%kind == e_register .and. x%n /= 0) then
      call take_predicate(carry)
      call add(whole_sum(to, register(x%register), number(x%n), register(no_register), carry))
      call add(whole_sum_go_on(to + 1, register(x%register + 1), number(ishft(x%n, -32)), carry))
      call give_predicate_back(carry)
    else
      do half = 1, registers_of(x%type)
        if (x%kind == e_register .and. x%register == to) exit
        call add(move(to + half - 1, operand(x, half)))
      end do
    end if
  end subroutine copy

  function with_signs(from, x) result(o)
    type(nv_operand), intent(in) :: from
    type(entry), intent(in) :: x
    type(nv_operand) :: o
    o = from
    o%is_negated = x%is_negated
    o%is_absolute = x%is_absolute
  end function with_signs

  subroutine move_away(x)
    type(entry), intent(inout) :: x
    integer :: to
    call take(registers_of(x%type), to)
    call copy(x, to)
    call release(x)
    x = entry(e_register, x%type, to, 0_int64)
  end subroutine move_away

  subroutine keep_from(first, count)                 ! a store will change these registers
    integer, intent(in) :: first, count
    integer :: i
    do i = 1, depth
      if (stack(i)%kind /= e_register) cycle
      if (stack(i)%register + registers_of(stack(i)%type) <= first .or. stack(i)%register >= first + count) cycle
      call move_away(stack(i))
    end do
  end subroutine keep_from

  ! ------ Registers, predicates and labels

  subroutine take(count, register)                   ! one behind the other, the first one is a multiple of count
    integer, intent(in) :: count
    integer, intent(out) :: register
    register = 0
    do while (register + count <= most_registers)
      if (all(uses(register:register + count - 1) == 0)) then
        uses(register:register + count - 1) = 1
        register_count = max(register_count, register + count)
        return
      end if
      register = register + count
    end do
    register = 0                                     ! nothing is made then, or only the variables are looked for
    uses(:count - 1) = uses(:count - 1) + 1
    has_room = .false.
  end subroutine take

  subroutine give_back(count, register)
    integer, intent(in) :: count, register
    uses(register:register + count - 1) = uses(register:register + count - 1) - 1
  end subroutine give_back

  subroutine take_predicate(p)                       ! without a free one, a condition on the stack becomes a number
    integer, intent(out) :: p
    integer :: i
    do p = 0, last_predicate
      if (predicate_uses(p) > 0) cycle
      predicate_uses(p) = 1
      return
    end do
    do i = 1, depth
      if (stack(i)%kind /= e_condition) cycle
      p = stack(i)%register
      call put_in_register(stack(i))
      if (predicate_uses(p) > 0) cycle
      predicate_uses(p) = 1
      return
    end do
    p = 0
    has_room = .false.
  end subroutine take_predicate

  subroutine give_predicate_back(p)
    integer, intent(in) :: p
    predicate_uses(p) = predicate_uses(p) - 1
  end subroutine give_predicate_back

  function new_label() result(label)
    integer :: label
    label_count = label_count + 1
    label = label_count
  end function new_label

  subroutine set_label(label)
    integer, intent(in) :: label
    label_at(label) = made_count + 1
  end subroutine set_label

  ! ------ Types and conditions

  function registers_of(type) result(count)
    integer, intent(in) :: type
    integer :: count
    count = type_bytes(type)/4
  end function registers_of

  function is_known(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    answer = type == t_i32 .or. type == t_u32 .or. type == t_i64 .or. type == t_u64 .or. type == t_f32
  end function is_known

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

  subroutine add(x)
    type(nv_instruction), intent(in) :: x
    type(nv_instruction), allocatable :: larger(:)
    if (made_count == size(made)) then
      allocate (larger(2*made_count))
      larger(:made_count) = made
      call move_alloc(larger, made)
    end if
    made_count = made_count + 1
    made(made_count) = x
  end subroutine add

  ! What the card has to know about a program for corners or points before it starts it. The bits of inputs, outputs and memory
  ! are already there
  subroutine write_header(code)
    type(buffer), intent(inout) :: code
    integer :: i, k, byte
    call put_field(0, stage)                         ! layout of this header
    call put_field(5, 4)                             ! its version
    call put_field(10, merge(1, 5, stage == of_corner))
    call put_field(17, 1)
    if (stage == of_corner) call put_field(140, 255) ! nobody reads the outputs of another corner
    if (stage == of_point) call put_field(14, 1)     ! the colour goes only to its own picture
    if (stage == of_point) header(160 + place_attribute/4 + 3) = .true.             ! the card refuses points without 1/w
    do i = 0, header_bytes - 1
      byte = 0
      do k = 0, 7
        if (header(8*i + k)) byte = ibset(byte, k)
      end do
      call put_byte_to(code, byte)
    end do
  end subroutine write_header

  subroutine put_field(first, n)
    integer, intent(in) :: first, n
    integer :: k
    do k = 0, 7
      if (btest(n, k)) header(first + k) = .true.
    end do
  end subroutine put_field

  subroutine write_bytes(code)
    type(buffer), intent(inout) :: code
    type(nv_instruction), allocatable :: ready(:)
    integer, allocatable :: place(:)
    logical, allocatable :: is_goal(:)
    integer :: i, k, ready_count, distance
    integer(int64) :: low, high
    allocate (is_goal(made_count))
    is_goal = .false.
    do i = 1, label_count
      is_goal(label_at(i)) = .true.
    end do
    call set_waits(made, made_count, is_goal, ready, ready_count, place)
    do i = 1, ready_count
      distance = 0
      if (ready(i)%target > 0) distance = place(label_at(ready(i)%target)) - (i + 1)
      call encode_instruction(ready(i), distance, low, high)
      do k = 0, 7
        call put_byte_to(code, int(iand(ishft(low, -8*k), 255_int64)))
      end do
      do k = 0, 7
        call put_byte_to(code, int(iand(ishft(high, -8*k), 255_int64)))
      end do
    end do
  end subroutine write_bytes

end module nv_code
