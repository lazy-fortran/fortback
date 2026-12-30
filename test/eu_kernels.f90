! Runs the machine code of the kernels in test/kernels in the interpreter and compares every bit with the same loop in Fortran.
! 29 rounds: three threads with eight lanes and one with five, where the memory behind must stay as it is.
program test_eu_kernels
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32
  use eu_machine, only: run_thread, memory, memory_start
  implicit none
  integer, parameter :: rounds = 29, groups = 4, room = 40
  integer(int32), parameter :: untouched = 1234567
  real(real32), parameter :: x = 0.1
  integer(int32), parameter :: n = -559038737
  real(real32) :: a(room), b(room), r
  integer(int32) :: k(room), expected(room), other(room), i, j, m
  do i = 1, room
    a(i) = (i - 15)*1.37
    b(i) = 3.0/i
    k(i) = mod(i*7, 9) - 1
  end do
  a(4) = 1.0e-42                                     ! below the normal numbers
  b(4) = 2.0e-42
  a(6) = huge(a)
  b(6) = huge(b)
  a(7) = 0

  expected = untouched
  do i = 1, rounds
    expected(i) = transfer(a(i) + b(i), i)
  end do
  call prepare()
  call run('sum', [address(0), address(1), address(2)], 0)
  call compare('sum', 2, expected)

  expected = untouched
  other = untouched
  do i = 1, rounds
    j = k(i)*3 + i - 1
    expected(i) = transfer((a(i)*b(i) - real(j)*0.5) + x, i)
    other(i) = ieor(shiftr(j, 2), n) - j
  end do
  call prepare()
  call run('expression', [address(0), address(1), address(3), address(2), address(4), &
                          int(transfer(x, i), int64), int(n, int64)], 0)
  call compare('expression', 2, expected)
  call compare('expression', 4, other)

  expected = untouched
  do i = 1, rounds
    if (a(i) > 0) then
      r = a(i)*2
      if (k(i) == 3) r = r + 1
    else
      r = -a(i)
    end if
    if (k(i) /= 5) expected(i) = transfer(r + merge(x, 0.25, 2 <= k(i)), i)
  end do
  call prepare()
  call run('branch', [address(0), address(3), address(2), int(transfer(x, i), int64)], 2)
  call compare('branch', 2, expected)
  expected = untouched
  do i = 1, rounds
    j = k(i)
    m = -((10 - j) + merge(1, 0, j >= 0 .and. j < 5))*int(real(j)*0.7)
    m = m + merge(1, 0, j > 3) - (8*j - (i - 1))
    expected(i) = m*m
  end do
  call prepare()
  call run('mixture', [address(3), address(4)], 0)
  call compare('mixture', 4, expected)
  print '(a)', 'kernels give the bits of the same loops in Fortran, in the interpreter'

contains

  function address(array) result(place)
    integer, intent(in) :: array
    integer(int64) :: place
    place = memory_start + 4096*array
  end function address

  subroutine prepare()                               ! arrays 0: a, 1: b, 2 and 4: results, 3: k
    integer(int32) :: words(room)
    memory = 0
    memory(0:4*room - 1) = transfer(a, memory)
    memory(4096:4095 + 4*room) = transfer(b, memory)
    words = untouched
    memory(8192:8191 + 4*room) = transfer(words, memory)
    memory(16384:16383 + 4*room) = transfer(words, memory)
    memory(12288:12287 + 4*room) = transfer(k, memory)
  end subroutine prepare

  subroutine run(name, parameters, row)              ! row: the number of the round in the second direction
    character(len=*), intent(in) :: name
    integer(int64), intent(in) :: parameters(:)
    integer, intent(in) :: row
    character(len=200) :: folder
    integer(int64), allocatable :: code(:)
    integer :: file, bytes, group, lane
    call get_command_argument(1, folder)
    open (newunit=file, file=trim(folder) // '/' // name // '.eu', access='stream', form='unformatted', status='old')
    inquire (file, size=bytes)
    allocate (code(bytes/8))
    read (file) code
    close (file)
    do group = groups - 1, 0, -1                      ! in any order
      call run_thread(code, [int(group, int32), int(row, int32), 0_int32], parameters, &
                      [(8*group + lane < rounds, lane=0, 7)])
    end do
  end subroutine run

  subroutine compare(name, array, expected)
    character(len=*), intent(in) :: name
    integer, intent(in) :: array
    integer(int32), intent(in) :: expected(room)
    integer(int32) :: found(room)
    integer :: i
    found = transfer(memory(4096*array:4096*array + 4*room - 1), found)
    if (all(found == expected)) return
    do i = 1, room
      if (found(i) /= expected(i)) print '(a,a,i0,2(1x,z8.8))', name, ' round ', i, found(i), expected(i)
    end do
    stop 1
  end subroutine compare

end program test_eu_kernels
