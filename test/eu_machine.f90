! Runs the instructions of a kernel for one thread, as volume 7 and volume 2a of the Kaby Lake PRM describe them: eight lanes, each
! with the address of its next instruction, registers and memory. It reads the 16 bytes itself and shares nothing with the encoder.
! What it does not know stops the test.
module eu_machine
  use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32
  implicit none
  private
  public :: run_thread, memory, memory_start

  integer(int64), parameter :: memory_start = int(z'7f1200000000', int64)
  integer(int8) :: memory(0:65535)
  integer(int8) :: registers(0:4095)
  logical :: flag(0:7)
  integer(int64) :: low, high
  integer, parameter :: size_of(0:9) = [4, 4, 2, 2, 1, 1, 8, 4, 8, 8]

contains

  subroutine run_thread(code, group, parameters, lanes)
    integer(int64), intent(in) :: code(0:), parameters(0:)
    integer(int32), intent(in) :: group(3)
    logical, intent(in) :: lanes(0:7)                ! switched on by who starts the thread
    integer :: here, n, count, steps, next(0:7), opcode
    logical :: on(0:7), is_small_kept
    registers = 85
    registers(4:7) = transfer(group(1), registers, 4)
    registers(24:27) = transfer(group(2), registers, 4)
    registers(28:31) = transfer(group(3), registers, 4)
    do n = 0, size(parameters) - 1
      registers(32 + 8*n:39 + 8*n) = transfer(parameters(n), registers, 8)
    end do
    here = 0
    next = merge(0, -1, lanes)
    is_small_kept = .false.
    do steps = 1, 10000
      call need(here >= 0 .and. mod(here, 16) == 0 .and. here/8 + 1 < size(code), 'jump out of the kernel')
      low = code(here/8)
      high = code(here/8 + 1)
      opcode = field(low, 0, 7)
      count = 2**field(low, 21, 3)
      call need(iand(low, int(z'f0003f80', int64)) == 0, 'unknown control bits')
      on = next == here .or. bit(low, 34)
      if (count < 8) on(count:) = .false.
      select case (opcode)
      case (34)                                      ! if
        call need(field(low, 16, 5) == 1, 'if without the flag')
        where (next == here) next = merge(here + 16, here + signed(ishft(high, -32)), flag)
        call go_on(next, here, signed(ishft(high, -32)))
        cycle
      case (36)                                      ! else
        where (next == here) next = here + signed(ishft(high, -32))
        call go_on(next, here, signed(ishft(high, -32)))
        cycle
      case (37)                                      ! endif
        where (next == here) next = here + 16
        call go_on(next, here, signed(ishft(high, -32)))
        cycle
      case (49)
        if (bit(high, 63)) then
          call need(field(low, 24, 4) == 7 .and. field(high, 5, 8) >= 112, 'end of thread')
          call need(all(registers(32*field(high, 5, 8):32*field(high, 5, 8) + 31) == registers(0:31)), 'payload of the end')
          call need(is_small_kept, 'small numbers are lost')
          return
        end if
        call exchange(on)
      case default
        if (field(low, 35, 2) == 0 .and. field(low, 53, 8) == 128) then
          call need(opcode == 6 .and. field(low, 14, 2) == 2 .and. ishft(high, -32) == 128, 'control register')
          is_small_kept = .true.
        else
          call calculate(opcode, count, on)
        end if
      end select
      where (next == here) next = here + 16
      here = here + 16
    end do
    call need(.false., 'no end')
  end subroutine run_thread

  subroutine go_on(next, here, distance)
    integer, intent(in) :: next(0:7), distance
    integer, intent(inout) :: here
    if (any(next == here + 16)) then
      here = here + 16
    else
      here = here + distance
    end if
  end subroutine go_on

  subroutine exchange(on)                            ! messages to the memory, one number for each lane
    logical, intent(in) :: on(0:7)
    integer :: n, bytes, from, to, start, kind, message
    integer(int64) :: address
    message = int(iand(ishft(high, -32), int(z'7fffffff', int64)))
    call need(field(low, 24, 4) == 12 .and. iand(message, int(z'83cff')) == int(z'000ff'), 'unit or message')
    bytes = 4*ibits(message, 8, 2)
    kind = ibits(message, 14, 5)
    start = 32*field(high, 5, 8)
    call need(bytes == 4 .or. bytes == 8, 'size in a message')
    if (kind == 16) call need(ibits(message, 25, 4) == 2 .and. ibits(message, 20, 5) == bytes/4, 'registers of a load')
    if (kind == 26) call need(ibits(message, 25, 4) == 2 + bytes/4 .and. ibits(message, 20, 5) == 0, 'registers of a store')
    call need(kind == 16 .and. field(low, 35, 2) == 1 .or. kind == 26 .and. field(low, 35, 2) == 0, 'kind of message')
    do n = 0, 7
      if (.not. on(n)) cycle
      address = transfer(registers(start + 8*n:start + 8*n + 7), address) - memory_start
      call need(address >= 0 .and. address + bytes <= size(memory) .and. mod(address, int(bytes, int64)) == 0, 'address')
      from = int(address)
      to = 32*field(low, 53, 8) + bytes*n
      if (kind == 16) registers(to:to + bytes - 1) = memory(from:from + bytes - 1)
      to = start + 64 + bytes*n
      if (kind == 26) memory(from:from + bytes - 1) = registers(to:to + bytes - 1)
    end do
  end subroutine exchange

  subroutine calculate(opcode, count, on)
    integer, intent(in) :: opcode, count
    logical, intent(in) :: on(0:7)
    integer :: n, to_type, x_type, y_type, place, bytes
    integer(int64) :: whole(0:7), a, b
    real(real32) :: x, y, r(0:7)
    logical :: is_real, truth
    to_type = field(low, 37, 4)
    x_type = field(low, 43, 4)
    y_type = field(high, 27, 4)
    is_real = x_type == 7
    call need(count*size_of(to_type) <= 64, 'too wide')
    if (opcode /= 1) call need((y_type == 7) .eqv. is_real, 'mixed operands')
    if (opcode /= 1 .and. opcode /= 16) call need((to_type == 7) .eqv. is_real, 'mixed result')
    if (opcode /= 1) call need(field(low, 41, 2) /= 3, 'a number as first operand')
    do n = 0, count - 1
      call read_operand(low, high, .true., n, count, a, x)
      if (opcode /= 1) call read_operand(low, high, .false., n, count, b, y)
      truth = .false.
      select case (opcode)
      case (1)
        whole(n) = a
        r(n) = x
        if (is_real .and. to_type /= 7) whole(n) = int(x, int64)
        if (.not. is_real) r(n) = real(a, real32)
      case (5)
        whole(n) = iand(a, b)
      case (6)
        whole(n) = ior(a, b)
      case (7)
        whole(n) = ieor(a, b)
      case (8)
        whole(n) = ishft(a, -int(iand(b, 31_int64)))
      case (9)
        whole(n) = ishft(a, int(iand(b, merge(63_int64, 31_int64, size_of(x_type) == 8))))
      case (12)
        whole(n) = shifta(a, int(iand(b, 31_int64)))
      case (16)
        select case (field(low, 24, 4))
        case (1)
          truth = merge(x == y, a == b, is_real)
        case (2)
          truth = .not. merge(x == y, a == b, is_real)
        case (3)
          truth = merge(x > y, a > b, is_real)
        case (4)
          truth = merge(x >= y, a >= b, is_real)
        case (5)
          truth = merge(x < y, a < b, is_real)
        case (6)
          truth = merge(x <= y, a <= b, is_real)
        case default
          call need(.false., 'condition')
        end select
        if (on(n)) flag(n) = truth
      case (64)
        whole(n) = a + b
        r(n) = x + y
      case (65)
        whole(n) = a*b
        r(n) = x*y
      case default
        call need(.false., 'unknown instruction')
      end select
    end do
    if (opcode == 16) return
    call need(field(low, 35, 2) == 1 .and. field(low, 61, 2) == 1, 'result')
    bytes = size_of(to_type)
    do n = 0, count - 1
      if (.not. on(n)) cycle
      if (field(low, 16, 5) == 1 .and. .not. flag(n)) cycle
      place = 32*field(low, 53, 8) + field(low, 48, 5) + bytes*n
      if (to_type == 7) registers(place:place + 3) = transfer(r(n), registers, 4)
      if (to_type /= 7) registers(place:place + bytes - 1) = transfer(whole(n), registers, bytes)
    end do
  end subroutine calculate

  subroutine read_operand(low, high, is_first, n, count, a, x)
    integer(int64), intent(in) :: low, high
    logical, intent(in) :: is_first
    integer, intent(in) :: n, count
    integer(int64), intent(out) :: a
    real(real32), intent(out) :: x
    integer :: file, type, at, rows, width, step, place, bytes, row_start
    integer(int64) :: bits
    integer, parameter :: distance(0:5) = [0, 1, 2, 4, 8, 16]
    file = merge(field(low, 41, 2), field(high, 25, 2), is_first)
    type = merge(field(low, 43, 4), field(high, 27, 4), is_first)
    at = merge(0, 32, is_first)
    a = 0
    x = 0
    if (file == 3) then
      bits = ishft(high, -32)
      if (is_first .and. (type == 8 .or. type == 9)) bits = high
      if (type == 6) then                            ! eight small numbers
        a = ibits(bits, 4*n, 4)
        return
      end if
    else
      call need(file == 1 .and. .not. bit(high, at + 13), 'operand')
      rows = distance(field(high, at + 21, 4))
      width = 2**field(high, at + 18, 3)
      step = distance(field(high, at + 16, 2))
      call need(width <= count .and. (width > 1 .or. step == 0), 'region')
      if (width == count .and. step /= 0) call need(rows == width*step, 'region of one row')
      bytes = size_of(type)
      row_start = 32*field(high, at + 5, 8) + field(high, at, 5) + bytes*rows*(n/width)
      call need(mod(row_start, 32) + bytes*(step*(width - 1) + 1) <= 32, 'row beyond its register')
      place = row_start + bytes*step*mod(n, width)
      bits = 0
      bits = transfer([registers(place:place + bytes - 1), spread(0_int8, 1, 8 - bytes)], bits)
    end if
    select case (type)
    case (0)
      a = iand(bits, int(z'ffffffff', int64))
    case (1)
      a = signed(bits)
    case (3)
      a = shifta(ishft(bits, 48), 48)
    case (7)
      x = transfer(signed(bits), x)
    case (8, 9)
      a = bits
    case default
      call need(.false., 'type')
    end select
    if (bit(high, at + 14) .and. file == 1) then
      a = -a
      x = -x
    end if
  end subroutine read_operand

  elemental function signed(bits) result(n)
    integer(int64), intent(in) :: bits
    integer(int32) :: n
    n = int(shifta(ishft(bits, 32), 32), int32)
  end function signed

  elemental function field(word, first, bits) result(n)
    integer(int64), intent(in) :: word
    integer, intent(in) :: first, bits
    integer :: n
    n = int(ibits(word, first, bits))
  end function field

  elemental function bit(word, place) result(answer)
    integer(int64), intent(in) :: word
    integer, intent(in) :: place
    logical :: answer
    answer = btest(word, place)
  end function bit

  subroutine need(truth, text)
    logical, intent(in) :: truth
    character(len=*), intent(in) :: text
    if (truth) return
    print '(a,a,2(1x,z16.16))', 'the EU cannot do this: ', text, low, high
    stop 1
  end subroutine need

end module eu_machine
