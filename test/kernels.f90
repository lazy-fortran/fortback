! Runs the machine code of the kernels in test/kernels in the interpreters for Intel and NVIDIA and compares every bit with the
! same loop in Fortran. 29 rounds: for Intel three threads with eight lanes and one with five, where the memory behind must stay
! as it is, for NVIDIA 29 threads.
!
! If the variable FORTBACK_KERNELS names a folder, the kernels for NVIDIA go there with their constants and the memory before and
! after, for a program that runs them on a card, such as calculate_blackwell of fortgpu.
program test_kernels
  use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real32
  use eu_machine, only: run_thread, memory, memory_start
  use nv_machine, only: run_nv_thread => run_thread, nv_memory => memory, problem
  use translated_files, only: kernel_code, translate_for_nvidia, nv_problem
  implicit none
  integer, parameter :: rounds = 29, groups = 4, room = 40
  integer(int32), parameter :: untouched = 1234567
  real(real32), parameter :: x = 0.1
  integer(int32), parameter :: n = -559038737
  real(real32) :: a(room), b(room), r
  integer(int64) :: long
  integer(int32) :: v, w, n_loop
  integer(int32) :: k(room), expected(room), other(room), i, j, m
  integer, parameter :: intel = 1, nvidia = 2
  integer :: maker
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
  do maker = intel, nvidia
    call prepare()
    call run('sum', [address(0), address(1), address(2)], 0)
    call compare('sum', 2, expected)
  end do

  expected = untouched
  other = untouched
  do i = 1, rounds
    j = k(i)*3 + i - 1
    expected(i) = transfer((a(i)*b(i) - real(j)*0.5) + x, i)
    other(i) = ieor(shiftr(j, 2), n) - j
  end do
  do maker = intel, nvidia
    call prepare()
    call run('expression', [address(0), address(1), address(3), address(2), address(4), &
                            int(transfer(x, i), int64), int(n, int64)], 0)
    call compare('expression', 2, expected)
    call compare('expression', 4, other)
  end do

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
  do maker = intel, nvidia
    call prepare()
    call run('branch', [address(0), address(3), address(2), int(transfer(x, i), int64)], 2)
    call compare('branch', 2, expected)
  end do
  expected = untouched
  do i = 1, rounds
    j = k(i)
    m = -((10 - j) + merge(1, 0, j >= 0 .and. j < 5))*int(real(j)*0.7)
    m = m + merge(1, 0, j > 3) - (8*j - (i - 1))
    expected(i) = m*m
  end do
  do maker = intel, nvidia
    call prepare()
    call run('mixture', [address(3), address(4)], 0)
    call compare('mixture', 4, expected)
  end do
  maker = nvidia
  do i = 1, rounds                                   ! loops with an early end, in each round another one
    j = k(i) + 8
    m = 0
    do while (j > 1)
      if (j == 11) exit
      if (mod(j, 2) == 0) then
        j = j/2
      else
        j = 3*j + 1
      end if
      m = m + 1
      if (m > 12) exit
    end do
    expected(i) = m*1000 + j
  end do
  call prepare()
  call run('loop', [address(3), address(2)], 0)
  call compare('loop', 2, expected)

  do i = 1, rounds                                   ! a number that one round of a loop leaves for the next one
    j = k(i)
    do n_loop = 0, 5
      w = ieor(3*j + n_loop, j - n_loop)
      if (n_loop > 0) j = j + v
      v = w
      j = j + merge(j - 7, j, j > 3)
    end do
    expected(i) = j + k(i)
  end do
  call prepare()
  call run('carried', [address(3), address(2)], 0)
  call compare('carried', 2, expected)

  do i = 1, rounds                                   ! numbers with 64 bits
    long = int(k(i), int64)*1234567890123_int64 - ishft(int(k(i) - 3, int64), 33)
    long = ieor(long, int(z'123456789abcdef', int64))
    if (long < -5_int64*k(i)) long = -long
    expected(i) = int(shifta(ishft(ishft(long, -7) + shifta(long, 40), 32), 32), int32)
  end do
  call prepare()
  call run('wide', [address(3), address(2)], 0)
  call compare('wide', 2, expected)

  do i = 1, rounds
    r = max(min(abs(a(i)), x), b(i) - 0.5)
    r = r - aint(r) + merge(1.0, 0.0, r < aint(r))
    expected(i) = transfer(merge(r, -x, a(i) > b(i)), i)
  end do
  call prepare()
  call run('limits', [address(0), address(1), address(2), int(transfer(x, i), int64)], 0)
  call compare('limits', 2, expected)

  call refuse('divide f32')                          ! its last bits would differ
  call refuse('divide i32')
  call refuse('add f64')
  call refuse('add i8')
  call refuse('if')                                  ! without its end
  call refuse('branch 0')                            ! no region
  print '(a)', 'kernels give the bits of the same loops in Fortran, in the interpreter'

contains

  subroutine refuse(operation)
    character(len=*), intent(in) :: operation
    character(len=*), parameter :: line = new_line('a')
    character(len=3) :: type
    type = 'i32'
    if (index(operation, ' f') > 0) type = 'f32'
    if (nv_problem('procedure test 0' // line // 'constant ' // type // ' 1' // line // 'constant ' // type // ' 1' // line // &
                   operation // line // 'return' // line // 'end_procedure' // line)) return
    print '(a,a)', 'NVIDIA: not refused: ', operation
    stop 1
  end subroutine refuse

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
    integer(int64), allocatable :: code(:)
    integer :: group, lane
    if (maker == nvidia) then
      call run_nvidia(name, parameters, row)
      return
    end if
    code = transfer(kernel_code('test/kernels/' // name // '.ir'), code)
    do group = groups - 1, 0, -1                      ! in any order
      call run_thread(code, [int(group, int32), int(row, int32), 0_int32], parameters, &
                      [(8*group + lane < rounds, lane=0, 7)])
    end do
  end subroutine run

  subroutine run_nvidia(name, parameters, row)
    character(len=*), intent(in) :: name
    integer(int64), intent(in) :: parameters(:)
    integer, intent(in) :: row
    integer(int64), allocatable :: code(:)
    integer(int32) :: table(4 + 2*size(parameters))
    character(len=40) :: sizes
    character(len=:), allocatable :: bytes
    integer :: thread, registers
    integer, parameter :: start = 3                  ! the first rounds come from another start
    call translate_for_nvidia('test/kernels/' // name // '.ir', bytes, registers)
    code = transfer(bytes, code)
    table = -1
    table(2:3) = [1, 0]
    table(5:) = transfer(parameters, table)
    nv_memory = memory
    do thread = rounds - 1, 0, -1
      table(1) = merge(start, 0, thread >= start)
      call run_nv_thread(code, table, mod(thread - table(1), 32), [(thread - table(1))/32, row - 1, 0])
      if (problem == '') cycle
      print '(a,a,i0,a,a)', name, ' round ', thread, ' on NVIDIA: ', problem
      stop 1
    end do
    table(1:2) = [0, row]
    call keep(name, '.nv', transfer(bytes, memory))
    call keep(name, '.table', transfer(table, memory))
    call keep(name, '.before', memory)
    call keep(name, '.expected', nv_memory)
    write (sizes, '(i0,1x,i0,a)') registers, rounds, new_line('a')
    call keep(name, '.sizes', transfer(trim(sizes), memory, len_trim(sizes)))
    memory = nv_memory
  end subroutine run_nvidia

  subroutine keep(name, kind, bytes)
    character(len=*), intent(in) :: name, kind
    integer(int8), intent(in) :: bytes(:)
    character(len=300) :: folder
    integer :: length, file
    call get_environment_variable('FORTBACK_KERNELS', folder, length)
    if (length == 0) return
    open (newunit=file, file=trim(folder) // '/' // name // kind, access='stream', form='unformatted', status='replace', &
          action='write')
    write (file) bytes
    close (file)
  end subroutine keep

  subroutine compare(name, array, expected)
    character(len=*), intent(in) :: name
    integer, intent(in) :: array
    integer(int32), intent(in) :: expected(room)
    integer(int32) :: found(room)
    integer :: i
    found = transfer(memory(4096*array:4096*array + 4*room - 1), found)
    if (all(found == expected)) return
    do i = 1, room
      if (found(i) /= expected(i)) print '(a,a,i0,a,i0,2(1x,z8.8))', name, ' maker ', maker, ' round ', i, found(i), expected(i)
    end do
    stop 1
  end subroutine compare

end program test_kernels
