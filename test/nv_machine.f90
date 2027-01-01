! Runs the instructions of a kernel for one thread of an NVIDIA card. It reads the 16 bytes itself and shares nothing with the
! encoder. It counts clocks as the card does: a result stands in its register only after its time, and the time of a load is
! long and ends with a barrier. Who reads or writes a register too early stops the test, where the card would go on with a wrong
! number. What it does not know stops the test, too.
!
! Programs for corners and points take their numbers from attributes, one for each four bytes of the addresses of the card, and leave
! theirs in given and colours.
!
! Facts from: Mesa 26.3.3, src/nouveau/compiler/nak (MIT): meaning of codes and fields, waiting times.
module nv_machine
  use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32, real64
  implicit none
  private
  public :: run_thread, memory, memory_start, problem, attributes, given, colours, image

  integer(int64), parameter :: memory_start = int(z'7f1200000000', int64)
  integer(int8) :: memory(0:65535)
  integer(int32) :: attributes(0:255), given(0:255), colours(0:3)
  character(len=:), allocatable :: problem           ! why the last run stopped, '' if it came to its end

  integer, parameter :: slow = 200, usual = 30       ! clocks
  integer(int32) :: r(0:255)
  logical :: p(0:7)
  integer :: written_at(0:255), read_until(0:255), predicate_at(0:7), barrier_until(0:5), barrier_from(0:5)
  integer :: now
  integer(int64) :: low, high

contains

  subroutine run_thread(code, table, thread, group)
    integer(int64), intent(in) :: code(0:)
    integer(int32), intent(in) :: table(0:)          ! of constants
    integer, intent(in) :: thread, group(3)
    integer :: here, steps, k, opcode, form, guard, to
    integer(int64) :: n
    logical :: region(0:15)
    integer(int32) :: x, y, z
    real(real32) :: real_x, real_y, real_z
    problem = ''
    r = -559038737
    r(255) = 0
    p = .false.
    p(7) = .true.
    written_at = 0
    read_until = 0
    predicate_at = 0
    barrier_until = 0
    barrier_from = 0
    region = .false.
    now = 100
    here = 0
    do steps = 1, 100000
      call need(here >= 0 .and. 2*here + 1 < size(code), 'jump out of the kernel')
      if (problem /= '') return
      low = code(2*here)
      high = code(2*here + 1)
      here = here + 1
      do k = 0, 5
        if (.not. bit(116 + k)) cycle
        call need(barrier_from(k) <= now, 'waits for a barrier that is not open yet')
        now = max(now, barrier_until(k))
      end do
      guard = field(12, 3)
      call use_predicate(guard)
      if (p(guard) .eqv. bit(15)) then               ! the barrier opens and closes anyway
        now = now + field(105, 4)
        cycle
      end if
      opcode = field(0, 12)
      form = field(9, 3)
      to = field(16, 8)
      select case (opcode)
      case (int(z'918'))                             ! pause
      case (int(z'94d'))
        do k = 0, 255
          call need(written_at(k) <= now, 'leaves before a result is there')
        end do
        colours = r(:3)
        return
      case (int(z'945'))
        call need(.not. region(field(16, 4)), 'region opened twice')
        region(field(16, 4)) = .true.
      case (int(z'941'))
        call need(region(field(16, 4)), 'region closed without being open')
        region(field(16, 4)) = .false.
      case (int(z'947'))
        n = ior(int(field(16, 8), int64), ishft(ior(ishft(low, -34), ishft(iand(high, 262143_int64), 30)), 8))
        n = shifta(ishft(n, 8), 8)
        call need(mod(n, 4_int64) == 0, 'jump into an instruction')
        here = here + int(n/4)
      case (int(z'919'))
        k = field(72, 8)
        call need(k == 33 .or. (k >= 37 .and. k <= 39), 'special register')
        if (k == 33) x = thread
        if (k > 33) x = group(max(1, k - 36))
        call write_slowly(to, [x])
      case (int(z'b82'))
        call need(field(24, 8) == 255 .and. field(54, 5) == 0 .and. .not. bit(91), 'form of a constant')
        k = field(38, 16)/4
        if (field(73, 3) == 4) call write_slowly(to, table(k:k))
        if (field(73, 3) == 5) call write_slowly(to, table(k:k + 1))
      case (int(z'321'))
        call need(field(24, 8) == 255 .and. field(32, 8) == 255 .and. field(74, 6) == 0, 'form of an input')
        call write_slowly(to, attributes(field(42, 8):field(42, 8)))
      case (int(z'322'))
        call need(field(24, 8) == 255 .and. field(64, 8) == 255 .and. field(74, 4) == 0, 'form of an output')
        given(field(42, 8)) = value(32)
        if (field(32, 8) /= 255) call keep_sources(field(32, 8), 1)
      case (int(z'326'))
        call need(field(32, 8) == 255 .and. field(76, 2) == 0 .and. field(81, 3) == 7, 'form of an input of a point')
        k = field(64, 8)
        call need(field(78, 2) == 0 .or. (field(78, 2) == 1 .and. k >= 32), 'kind of an input of a point')
        call write_slowly(to, attributes(k:k))
      case (int(z'd61'))
        call need(field(40, 16) == 65535 .and. field(56, 8) == 32 .and. field(64, 8) == to + 2 .and. field(72, 9) == 15 .and. &
                  field(81, 3) == 7 .and. field(87, 4) == 0 .and. bit(91), 'form of an image')
        call need(mod(field(24, 8), 2) == 0, 'registers of a place')
        call need(to + 3 < 254, 'registers of an image')
        k = field(24, 8)
        call write_slowly(to, transfer(image(transfer(register_at(k), real_x), transfer(register_at(k + 1), real_x), &
                                             value(32)), r, 4))
        call keep_sources(k, 2)
        call keep_sources(field(32, 8), 1)
      case (int(z'981'), int(z'986'))
        call reach_memory(opcode == int(z'986'))
      case default
        call need(form == 1 .or. form == 2 .or. form == 4, 'form of an instruction')
        opcode = field(0, 9)
        x = 0
        z = 0
        if (.not. any(opcode == [2, 264, 263, 262, 261])) x = value(24)
        if (form == 2) then
          z = int(ishft(low, -32), int32)
          y = value(64)
        else
          if (any(opcode == [32, 35, 16, 36, 37, 18, 25])) z = value(64)
          if (form == 1) y = value(32)
          if (form == 4) y = int(shifta(low, 32), int32)
        end if
        real_x = with_signs(transfer(x, real_x), 73, 72)
        real_y = with_signs(transfer(y, real_y), 74, 75)
        real_z = with_signs(transfer(z, real_z), 74, 75)
        if (form == 2) real_z = transfer(z, real_z)
        if (form == 1) real_y = with_signs(transfer(y, real_y), 62, 63)
        if (form == 4) real_y = transfer(y, real_y)
        select case (opcode)
        case (2)
          call need(field(72, 4) == 15, 'move for some lanes')
          call write_soon(to, [y])
        case (33)
          if (form == 2) call write_soon(to, [transfer(real_x + real_z, x)])
          if (form /= 2) call write_soon(to, [transfer(real_x + real_y, x)])
        case (32)
          call need(field(78, 2) == 0 .or. field(78, 2) == 3, 'direction of rounding')
          if (field(78, 2) == 3) then
            call write_soon(to, [transfer(shortened(real(real_x, real64)*real_y), x)])
          else
            call write_soon(to, [transfer(real_x*real_y, x)])
          end if
        case (9)
          call use_predicate(field(87, 3))
          if (p(field(87, 3)) .neqv. bit(90)) then
            call write_soon(to, [transfer(min(real_x, real_y), x)])
          else
            call write_soon(to, [transfer(max(real_x, real_y), x)])
          end if
        case (11)
          call need(field(74, 2) == 0 .and. field(87, 4) == 7, 'comparison with more')
          call write_predicate(field(81, 3), holds(field(76, 3), real_x < real_y, real_x == real_y, real_x > real_y) .or. &
                               (bit(79) .and. .not. (real_x < real_y .or. real_x == real_y .or. real_x > real_y)))
        case (264)
          select case (field(74, 6))
          case (4)
            call write_slowly(to, [transfer(1/real_y, x)])
          case (8)
            call write_slowly(to, [transfer(sqrt(real_y), x)])
          case default
            call need(.false., 'real function')
          end select
        case (263)
          call need(field(78, 2) == 1, 'direction')
          call write_slowly(to, [transfer(aint(real_y) - merge(1.0, 0.0, aint(real_y) > real_y), x)])
        case (262)
          n = iand(int(y, int64), int(z'ffffffff', int64))
          if (bit(74)) n = y
          call write_slowly(to, [transfer(real(n, real32), x)])
        case (261)
          call need(bit(72) .and. field(78, 2) == 3, 'real to whole number')
          call write_slowly(to, [int(real_y, int32)])
        case (16)
          call add_up(to, x, y, z)
        case (36)
          call write_soon(to, [lower(int(x, int64)*y + z)])
        case (37)
          call need(.not. bit(73) .and. z == 0, 'wide product')
          n = without_sign(x)*without_sign(y)
          call write_soon(to, [lower(n), lower(ishft(n, -32))])
        case (12)
          call compare(x, y)
        case (18)
          z = 0
          do k = 0, 31
            guard = 4*merge(1, 0, btest(x, k)) + 2*merge(1, 0, btest(y, k))
            if (bit(72 + guard)) z = ibset(z, k)
          end do
          call write_soon(to, [z])
        case (25)
          call shift(to, x, y, z)
        case (7)
          call use_predicate(field(87, 3))
          if (p(field(87, 3)) .eqv. bit(90)) x = y
          call write_soon(to, [x])
        case default
          call need(.false., 'unknown instruction')
        end select
      end select
      if (problem /= '') return
      now = now + field(105, 4)
    end do
    call need(.false., 'no end')
  end subroutine run_thread

  function shortened(exact) result(x)                ! rounded toward zero
    real(real64), intent(in) :: exact
    real(real32) :: x
    x = real(exact, real32)
    if (abs(real(x, real64)) > abs(exact)) x = nearest(x, -sign(1.0, x))
  end function shortened

  function image(u, v, handle) result(numbers)       ! any four numbers that show each operand and its place
    real(real32), intent(in) :: u, v
    integer(int32), intent(in) :: handle
    real(real32) :: numbers(4)
    numbers = [u - 2*v, u*v, real(handle), v]
  end function image

  subroutine add_up(to, x, y, z)
    integer, intent(in) :: to
    integer(int32), intent(in) :: x, y, z
    integer(int64) :: a, b, sum
    call need(z == 0, 'sum of three')
    a = without_sign(x)
    b = without_sign(y)
    if (bit(74)) then                                ! the upper half
      if (bit(72)) a = without_sign(not(x))
      if (bit(63) .and. field(9, 3) == 1) b = without_sign(not(y))
      call use_predicate(field(87, 3))
      sum = a + b
      if (p(field(87, 3)) .neqv. bit(90)) sum = sum + 1
    else
      if (bit(72)) a = without_sign(not(x)) + 1
      if (bit(63) .and. field(9, 3) == 1) b = without_sign(not(y)) + 1
      sum = a + b
      call write_predicate(field(81, 3), btest(sum, 32))
    end if
    call write_soon(to, [lower(sum)])
  end subroutine add_up

  subroutine compare(x, y)
    integer(int32), intent(in) :: x, y
    integer(int64) :: a, b
    logical :: lower_half
    call need(field(74, 2) == 0 .and. field(87, 4) == 7, 'comparison with more')
    a = x
    b = y
    if (.not. bit(73)) a = without_sign(x)
    if (.not. bit(73)) b = without_sign(y)
    lower_half = a == b
    if (bit(72)) then
      call use_predicate(field(68, 3))
      lower_half = p(field(68, 3))
      if (a /= b) lower_half = holds(field(76, 3), a < b, .false., a > b)
      call write_predicate(field(81, 3), lower_half)
    else
      call write_predicate(field(81, 3), holds(field(76, 3), a < b, a == b, a > b))
    end if
  end subroutine compare

  subroutine shift(to, x, y, z)
    integer, intent(in) :: to
    integer(int32), intent(in) :: x, y, z
    integer(int64) :: n
    integer :: distance
    call need(bit(75), 'shift beyond the end')
    n = ior(without_sign(x), ishft(int(z, int64), 32))
    distance = iand(y, 63)
    if (bit(74)) distance = iand(y, 31)
    if (.not. bit(76)) then
      n = ishft(n, distance)
    else if (bit(73)) then
      n = ishft(n, -distance)
    else
      n = shifta(n, distance)
    end if
    if (bit(80)) n = ishft(n, -32)
    call write_soon(to, [lower(n)])
  end subroutine shift

  subroutine reach_memory(stores)
    logical, intent(in) :: stores
    integer(int64) :: address
    integer :: first, count, k, register
    first = field(24, 8)
    call need(mod(first, 2) == 0 .and. bit(90) .and. bit(91) .and. bit(72), 'form of an address')
    count = field(73, 3) - 3
    call need(count == 1 .or. count == 2, 'size in memory')
    k = register_at(first)
    k = register_at(first + 1)
    if (problem /= '') return
    address = ior(without_sign(r(first)), ishft(int(r(first + 1), int64), 32)) + shifta(ishft(int(field(40, 24)), 8), 8)
    address = address - memory_start
    call need(address >= 0 .and. address + 4*count <= size(memory) .and. mod(address, 4_int64*count) == 0, 'address')
    if (problem /= '') return
    call keep_sources(first, 2)
    if (stores) then
      register = field(32, 8)
      do k = 0, count - 1
        memory(address + 4*k:address + 4*k + 3) = transfer(register_at(register + merge(0, k, register == 255)), memory, 4)
      end do
      if (register /= 255) call keep_sources(register, count)
    else
      call write_slowly(field(16, 8), transfer(memory(address:address + 4*count - 1), r, count))
    end if
  end subroutine reach_memory

  ! ------ Registers and their times

  function value(first) result(n)
    integer, intent(in) :: first
    integer(int32) :: n
    n = register_at(field(first, 8))
  end function value

  function register_at(k) result(n)
    integer, intent(in) :: k
    integer(int32) :: n
    call need(written_at(k) <= now, 'reads a register too early')
    n = r(k)
  end function register_at

  subroutine keep_sources(first, count)              ! the instruction reads them some time later
    integer, intent(in) :: first, count
    integer :: barrier, k
    barrier = field(113, 3)
    k = now + slow/2
    if (barrier < 7) then
      barrier_until(barrier) = max(barrier_until(barrier), k)
      barrier_from(barrier) = now + 2
    end if
    read_until(first:first + count - 1) = max(read_until(first:first + count - 1), k)
  end subroutine keep_sources

  subroutine write_slowly(to, numbers)
    integer, intent(in) :: to
    integer(int32), intent(in) :: numbers(:)
    integer :: barrier
    barrier = field(110, 3)
    call write_at(to, numbers, now + slow)
    if (barrier == 7) return
    barrier_until(barrier) = max(barrier_until(barrier), now + slow)
    barrier_from(barrier) = now + 2
  end subroutine write_slowly

  subroutine write_soon(to, numbers)
    integer, intent(in) :: to
    integer(int32), intent(in) :: numbers(:)
    call write_at(to, numbers, now + usual)
  end subroutine write_soon

  subroutine write_at(to, numbers, time)
    integer, intent(in) :: to, time
    integer(int32), intent(in) :: numbers(:)
    if (to == 255) return
    call need(to + size(numbers) <= 254 .and. mod(to, size(numbers)) == 0, 'register of a result')
    if (problem /= '') return
    call need(all(written_at(to:to + size(numbers) - 1) <= now), 'writes before an older result')
    call need(all(read_until(to:to + size(numbers) - 1) <= now), 'writes to a register that is still read')
    r(to:to + size(numbers) - 1) = numbers
    written_at(to:to + size(numbers) - 1) = time
  end subroutine write_at

  subroutine use_predicate(k)
    integer, intent(in) :: k
    call need(predicate_at(k) <= now, 'reads a predicate too early')
  end subroutine use_predicate

  subroutine write_predicate(k, answer)
    integer, intent(in) :: k
    logical, intent(in) :: answer
    if (k == 7) return
    call need(predicate_at(k) <= now, 'writes before an older predicate')
    p(k) = answer
    predicate_at(k) = now + usual
  end subroutine write_predicate

  ! ------ Numbers and fields

  function holds(condition, is_less, is_equal, is_greater) result(answer)
    integer, intent(in) :: condition
    logical, intent(in) :: is_less, is_equal, is_greater
    logical :: answer
    answer = (btest(condition, 0) .and. is_less) .or. (btest(condition, 1) .and. is_equal) .or. &
             (btest(condition, 2) .and. is_greater)
  end function holds

  function with_signs(x, absolute_bit, negated_bit) result(y)
    real(real32), intent(in) :: x
    integer, intent(in) :: absolute_bit, negated_bit
    real(real32) :: y
    y = x
    if (bit(absolute_bit)) y = abs(y)
    if (bit(negated_bit)) y = -y
  end function with_signs

  function without_sign(x) result(n)
    integer(int32), intent(in) :: x
    integer(int64) :: n
    n = iand(int(x, int64), int(z'ffffffff', int64))
  end function without_sign

  function lower(n) result(x)
    integer(int64), intent(in) :: n
    integer(int32) :: x
    x = int(shifta(ishft(n, 32), 32), int32)
  end function lower

  function field(first, bits) result(n)
    integer, intent(in) :: first, bits
    integer :: n
    integer(int64) :: word
    if (first >= 64) then
      word = ishft(high, 64 - first)
    else
      word = ior(ishft(low, -first), ishft(high, 64 - first))
    end if
    n = int(iand(word, ishft(1_int64, bits) - 1))
  end function field

  function bit(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    answer = field(k, 1) == 1
  end function bit

  subroutine need(is_right, text)
    logical, intent(in) :: is_right
    character(len=*), intent(in) :: text
    if (is_right .or. problem /= '') return
    problem = text
  end subroutine need

end module nv_machine
