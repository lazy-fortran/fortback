! The instructions of the execution units (EU) of Intel graphics, generation 9.5, as 16 bytes each.
!
! Facts from: Intel Kaby Lake PRM volume 2b (codes), volume 2d (places of the fields) and volume 7 (regions, message
! descriptors), Ivy Bridge PRM volume 2 part 2 (descriptor of the message that ends a thread).
module eu_instructions
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: eu_operand, eu_instruction, encode_instruction, lanes_at, one_at, low_halves_at, number, nothing, negated
  public :: eu_bytes, register_bytes, f_special, f_general, f_number, r_nothing, r_control
  public :: eu_mov, eu_sel, eu_and, eu_or, eu_xor, eu_shr, eu_shl, eu_asr, eu_cmp, eu_if, eu_else, eu_endif, eu_send, &
            eu_add, eu_mul
  public :: eu_ud, eu_d, eu_uw, eu_w, eu_v, eu_f, eu_uq, eu_q
  public :: when_equal, when_not_equal, when_greater, when_greater_equal, when_less, when_less_equal
  public :: to_spawner, to_memory, end_message, read_lanes, write_lanes

  integer, parameter :: eu_bytes = 16                ! of an instruction
  integer, parameter :: register_bytes = 32

  integer, parameter :: eu_mov = 1, eu_sel = 2, eu_and = 5, eu_or = 6, eu_xor = 7, eu_shr = 8, eu_shl = 9, eu_asr = 12, &
                        eu_cmp = 16, eu_if = 34, eu_else = 36, eu_endif = 37, eu_send = 49, eu_add = 64, eu_mul = 65

  ! Types: unsigned and signed whole numbers of 32, 16 and 64 bits, real ones of 32. eu_v: eight signed numbers of 4 bits,
  ! only as a number in the instruction. It has the code of a type that numbers in the instruction do not have
  integer, parameter :: eu_ud = 0, eu_d = 1, eu_uw = 2, eu_w = 3, eu_v = 6, eu_f = 7, eu_uq = 8, eu_q = 9

  integer, parameter :: when_equal = 1, when_not_equal = 2, when_greater = 3, when_greater_equal = 4, when_less = 5, &
                        when_less_equal = 6

  integer, parameter :: f_special = 0, f_general = 1, f_number = 3
  integer, parameter :: r_nothing = 0, r_control = 128                 ! special registers

  integer, parameter :: to_spawner = 7, to_memory = 12                 ! units that take messages

  type :: eu_operand
    integer :: file = f_special
    integer :: type = eu_ud
    integer :: register = r_nothing
    integer :: byte = 0                              ! within the register
    integer :: rows = 0, width = 1, step = 1         ! distance of rows, elements in a row, their distance
    logical :: is_negated = .false.
    integer(int64) :: n = 0                          ! f_number: its bits
  end type eu_operand

  type :: eu_instruction
    integer :: code = 0
    integer :: lanes = 8
    logical :: for_all = .false.                     ! also for lanes that are switched off
    logical :: is_conditional = .false.              ! only for lanes whose bit in f0.0 is set
    logical :: switches = .false.                    ! waits for its end, needed for the control register
    integer :: condition = 0                         ! what a comparison writes to f0.0
    type(eu_operand) :: to, x, y
    integer :: jump = 0, join = 0                    ! bytes from here, for if, else and endif
    integer :: unit = 0                              ! eu_send: who gets the message
    integer :: message = 0                           ! what it shall do
    logical :: is_last = .false.                     ! the thread ends
  end type eu_instruction

contains

  function lanes_at(register, type) result(o)        ! a number for each of eight lanes
    integer, intent(in) :: register, type
    type(eu_operand) :: o
    o%file = f_general
    o%type = type
    o%register = register
    o%rows = 8
    o%width = 8
    if (type == eu_uq .or. type == eu_q) then        ! a row must not go beyond its register
      o%rows = 4
      o%width = 4
    end if
  end function lanes_at

  function low_halves_at(register, type) result(o)   ! the lowest 32 bits of eight numbers with 64
    integer, intent(in) :: register, type
    type(eu_operand) :: o
    o = lanes_at(register, type)
    o%width = 4
    o%step = 2
  end function low_halves_at

  function one_at(register, byte, type) result(o)    ! the same number for all lanes
    integer, intent(in) :: register, byte, type
    type(eu_operand) :: o
    o%file = f_general
    o%type = type
    o%register = register
    o%byte = byte
    o%step = 0
  end function one_at

  function number(n, type) result(o)                 ! only as the last operand, 64 bits only with one operand
    integer(int64), intent(in) :: n
    integer, intent(in) :: type
    type(eu_operand) :: o
    o%file = f_number
    o%type = type
    o%n = n
  end function number

  function nothing(type) result(o)                   ! the result is not kept
    integer, intent(in) :: type
    type(eu_operand) :: o
    o%type = type
  end function nothing

  function negated(x) result(o)
    type(eu_operand), intent(in) :: x
    type(eu_operand) :: o
    o = x
    o%is_negated = .not. x%is_negated
  end function negated

  ! Messages for memory: eight addresses with 64 bits in two registers, for a write the numbers behind them. bytes: 4 or 8 of a
  ! number. Every address is one of the address space, there is no table
  function read_lanes(bytes) result(message)
    integer, intent(in) :: bytes
    integer :: message
    message = memory_message(16, bytes, 2, bytes/4)
  end function read_lanes

  function write_lanes(bytes) result(message)
    integer, intent(in) :: bytes
    integer :: message
    message = memory_message(26, bytes, 2 + bytes/4, 0)
  end function write_lanes

  function memory_message(kind, bytes, sent, received) result(message)
    integer, intent(in) :: kind, bytes, sent, received                 ! the last two in registers
    integer :: message
    integer, parameter :: no_table = 255
    message = ior(no_table, ishft(bytes/4, 8))
    message = ior(message, ishft(kind, 14))
    message = ior(message, ior(ishft(received, 20), ishft(sent, 25)))
  end function memory_message

  ! For the spawner, with a copy of r0 in one register. The thread is done, the memory of its payload is not given back here
  function end_message() result(message)
    integer :: message
    message = ior(ishft(1, 4), ishft(1, 25))
  end function end_message

  subroutine encode_instruction(i, low, high)
    type(eu_instruction), intent(in) :: i
    integer(int64), intent(out) :: low, high         ! bytes 0 to 7, bytes 8 to 15
    low = 0
    high = 0
    call put(low, 0, 7, i%code)
    if (i%switches) call put(low, 14, 2, 2)
    if (i%is_conditional) call put(low, 16, 4, 1)
    call put(low, 21, 3, power_of(i%lanes))
    call put(low, 24, 4, i%condition)
    if (i%for_all) call put(low, 34, 1, 1)
    call put(low, 35, 2, i%to%file)
    call put(low, 37, 4, i%to%type)
    call put(low, 48, 5, i%to%byte)
    call put(low, 53, 8, i%to%register)
    call put(low, 61, 2, step_code(i%to%step))
    select case (i%code)
    case (eu_if, eu_else)
      call put(low, 41, 2, f_number)
      call put(low, 43, 4, eu_d)
      call put(high, 0, 32, i%join)
      call put(high, 32, 32, i%jump)
    case (eu_endif)
      call put(high, 25, 2, f_number)
      call put(high, 27, 4, eu_d)
      call put(high, 32, 32, i%jump)
    case (eu_send)
      call put(low, 24, 4, i%unit)
      call put_first(i%x, low, high)
      call put(high, 25, 2, f_number)
      call put(high, 32, 31, i%message)
      if (i%is_last) call put(high, 63, 1, 1)
    case default
      call put_first(i%x, low, high)
      if (i%code /= eu_mov) call put_second(i%y, high)
    end select
  end subroutine encode_instruction

  subroutine put_first(o, low, high)
    type(eu_operand), intent(in) :: o
    integer(int64), intent(inout) :: low, high
    call put(low, 41, 2, o%file)
    call put(low, 43, 4, o%type)
    if (o%file == f_number) then
      if (o%type == eu_uq .or. o%type == eu_q) then
        high = o%n
      else
        high = ishft(o%n, 32)
      end if
    else
      call put_region(o, high, 0)
    end if
  end subroutine put_first

  subroutine put_second(o, high)
    type(eu_operand), intent(in) :: o
    integer(int64), intent(inout) :: high
    call put(high, 25, 2, o%file)
    call put(high, 27, 4, o%type)
    if (o%file == f_number) then
      high = ior(high, ishft(o%n, 32))
    else
      call put_region(o, high, 32)
    end if
  end subroutine put_second

  subroutine put_region(o, word, first)
    type(eu_operand), intent(in) :: o
    integer(int64), intent(inout) :: word
    integer, intent(in) :: first
    call put(word, first, 5, o%byte)
    call put(word, first + 5, 8, o%register)
    if (o%is_negated) call put(word, first + 14, 1, 1)
    call put(word, first + 16, 2, step_code(o%step))
    call put(word, first + 18, 3, power_of(o%width))
    call put(word, first + 21, 4, step_code(o%rows))
  end subroutine put_region

  subroutine put(word, first, bits, value)           ! the lowest bits of value
    integer(int64), intent(inout) :: word
    integer, intent(in) :: first, bits, value
    word = ior(word, ishft(iand(int(value, int64), ishft(1_int64, bits) - 1), first))
  end subroutine put

  function power_of(count) result(k)                 ! count = 2**k
    integer, intent(in) :: count
    integer :: k
    k = 0
    do while (ishft(1, k) < count)
      k = k + 1
    end do
  end function power_of

  function step_code(distance) result(k)             ! 0, 1, 2, 4, 8 are 0, 1, 2, 3, 4
    integer, intent(in) :: distance
    integer :: k
    k = 0
    if (distance > 0) k = power_of(distance) + 1
  end function step_code

end module eu_instructions
