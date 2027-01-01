! Runs the programs in test/stages, which calculate corners and colours of points, in the interpreter for NVIDIA. The results are
! those of the same formulas in Fortran, and the headers for the card are compared word by word.
program test_stages
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use nv_machine, only: run_thread, memory, memory_start, problem, attributes, given, colours, image
  use translated_files, only: translate_for_nvidia, nv_problem
  implicit none
  integer, parameter :: header_bytes = 128
  integer(int64), allocatable :: code(:)
  integer(int32) :: table(0:7), header(0:31), expected(0:31)
  integer :: registers, i, vertex, copy
  real(real32) :: numbers(0:3), x, w, place(4), smooth(0:3), c(4), own
  real(real32), parameter :: factor = 0.7

  call translate('corner')
  expected = 0
  expected(0) = 1 + 4*2**5 + 1*2**10 + 1*2**17 + 2**26                 ! corners, version 4, loads from memory
  expected(4) = shiftl(255, 12)
  expected(6) = 2**1 + 2**6                          ! inputs 1 and 6
  expected(10) = shiftl(3, 14 + 16)                  ! number of the copy and of the corner
  expected(13) = 0
  call put_bits(expected, 400 + 28, 4)               ! the place
  call put_bits(expected, 432, 1)
  call put_bits(expected, 432 + 7, 1)
  call compare_header('corner')
  numbers = [1.5, -2.25, 3.0e-3, 7.0e5]
  memory = 0
  memory(64:79) = transfer(numbers, memory, 16)
  table = -1
  table(4:5) = transfer(memory_start + 64, table, 2)
  table(7) = transfer(factor, 0_int32)              ! the second half of parameter 1
  do copy = 0, 3
    do vertex = 0, 5
      attributes = -1
      given = -1
      own = -0.1*vertex
      attributes(190) = copy
      attributes(191) = vertex
      attributes(32 + 1) = transfer(own, 0_int32)
      attributes(32 + 6) = vertex - 3
      call run_thread(code, table, 0, [0, 0, 0])
      call need(problem == '', 'corner: ' // problem)
      call need(given(28) == transfer(numbers(copy)*factor + own, 0_int32), 'corner: x')
      call need(given(29) == transfer(real(vertex), 0_int32), 'corner: y')
      call need(given(30) == transfer(-real(vertex - 3), 0_int32), 'corner: z')
      call need(given(31) == transfer(1.0, 0_int32), 'corner: w')
      call need(given(32) == transfer(abs(own), 0_int32), 'corner: number 0')
      call need(given(39) == vertex + 100*copy, 'corner: number 7')
      call need(count(given /= -1) == 6 - merge(1, 0, vertex + 100*copy == -1), 'corner: more than its outputs')
    end do
  end do

  call translate('point')
  expected = 0
  expected(0) = 2 + 4*2**5 + 5*2**10 + 2**14 + 1*2**17
  call put_bits(expected, 160 + 28, 2)               ! x and y
  call put_bits(expected, 160 + 31, 1)               ! 1/w
  do i = 0, 3
    if (i /= 1) call put_bits(expected, 192 + 2*i + 1, 1)                        ! with perspective
  end do
  call put_bits(expected, 192 + 2*5, 1)              ! the same for the whole triangle
  call put_bits(expected, 192 + 2*6, 1)
  call put_bits(expected, 576, 4)
  call compare_header('point')
  table = -1
  table(4) = 5*2**20 + 17
  do i = 1, 40
    attributes = -1
    w = 0.3 + 0.11*i
    place = [0.5 + i, 7.5, 0.0, w]
    smooth = [0.37*i, 0.0, -0.01*i, 0.9/i]
    attributes(28:31) = transfer(place, 0_int32, 4)
    attributes(32:35) = transfer(smooth, 0_int32, 4)
    attributes(33) = -1
    attributes(37) = transfer(30.25, 0_int32)
    attributes(38) = i
    call run_thread(code, table, 0, [0, 0, 0])
    call need(problem == '', 'point: ' // problem)
    smooth = toward_zero(real(smooth, real64)*(1/w))
    c = image(smooth(2), smooth(3), table(4))
    x = smooth(0)
    if (.not. 30.25 < place(1)) then
      c = [c(2), 7.5, 0.5, x*c(4)]
      if (mod(i, 2) == 1) c(1:2) = [x, -x]
    end if
    call need(all(colours == transfer(c, 0_int32, 4)), 'point: colours')
  end do

  call translate('image')
  attributes = -1
  attributes(31) = transfer(1.0, 0_int32)
  attributes(32:33) = transfer([0.25, 0.75], 0_int32, 2)
  call run_thread(code, table, 0, [0, 0, 0])
  call need(problem == '', 'image: ' // problem)
  call need(all(colours == transfer(image(0.75, -0.25, 9), 0_int32, 4)), 'image: colours')

  call translate('flat')                             ! nothing in perspective, but the card wants 1/w
  expected = 0
  expected(0) = 2 + 4*2**5 + 5*2**10 + 2**14 + 1*2**17
  call put_bits(expected, 160 + 31, 1)
  call put_bits(expected, 192 + 2*5, 1)
  call put_bits(expected, 576, 1)
  call compare_header('flat')
  attributes = -1
  attributes(37) = transfer(0.375, 0_int32)
  call run_thread(code, table, 0, [0, 0, 0])
  call need(problem == '' .and. colours(0) == transfer(0.375, 0_int32), 'flat: colour')

  call refuse('stage 3', 'an unknown stage')
  call refuse('stage 1/input f32 -4/output f32 0', 'the place of a point for a corner')
  call refuse('stage 1/flat_input f32 0/output f32 0', 'a number of the whole triangle for a corner')
  call refuse('stage 1/input f32 128/output f32 0', 'an input that does not exist')
  call refuse('stage 1/round 2/output i32 0', 'a third number of a corner')
  call refuse('stage 1/constant i64 1/output i64 0', 'an output with 64 bits')
  call refuse('stage 2/input i32 0/output i32 0', 'a whole number between corners')
  call refuse('stage 2/input f32 0/flat_input f32 0/add f32/output f32 0', 'one input in two ways')
  call refuse('stage 2/constant f32 0/output f32 4', 'a fifth number of a colour')
  call refuse('stage 2/round 0/output i32 0', 'the number of a round for a point')
  call refuse('stage 1/constant f32 0/constant f32 0/constant i32 0/sample 0', 'an image for a corner')
  call refuse('input f32 0/discard', 'an input for a kernel')
  call refuse('constant f32 0/output f32 0', 'an output of a kernel')
  print '(a)', 'programs for corners and points give the numbers of the same formulas in Fortran'

contains

  subroutine translate(name)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: bytes
    character(len=300) :: folder
    integer :: length, file
    call translate_for_nvidia('test/stages/' // name // '.ir', bytes, registers)
    header = transfer(bytes(:header_bytes), header)
    code = transfer(bytes(header_bytes + 1:), code)
    call get_environment_variable('FORTBACK_KERNELS', folder, length)
    if (length == 0) return
    open (newunit=file, file=trim(folder) // '/' // name // '.stage', access='stream', form='unformatted', status='replace', &
          action='write')
    write (file) bytes
    close (file)
  end subroutine translate

  subroutine put_bits(words, first, bits)
    integer(int32), intent(inout) :: words(0:)
    integer, intent(in) :: first, bits
    integer :: k
    do k = first, first + bits - 1
      words(k/32) = ibset(words(k/32), mod(k, 32))
    end do
  end subroutine put_bits

  subroutine compare_header(name)
    character(len=*), intent(in) :: name
    integer :: k
    do k = 0, 31
      if (header(k) == expected(k)) cycle
      print '(a,a,i0,2(1x,z8.8))', name, ': word of the header ', k, header(k), expected(k)
      stop 1
    end do
  end subroutine compare_header

  elemental function toward_zero(exact) result(x)
    real(real64), intent(in) :: exact
    real(real32) :: x
    x = real(exact, real32)
    if (abs(real(x, real64)) > abs(exact)) x = nearest(x, -sign(1.0, x))
  end function toward_zero

  subroutine refuse(operations, what)                ! one behind the other, with / in between
    character(len=*), intent(in) :: operations, what
    character(len=:), allocatable :: text
    integer :: k
    text = operations
    do k = 1, len(text)
      if (text(k:k) == '/') text(k:k) = new_line('a')
    end do
    call need(nv_problem('procedure p 16' // new_line('a') // text // new_line('a') // 'end_procedure' // new_line('a')), &
              'not refused: ' // what)
  end subroutine refuse

  subroutine need(is_right, text)
    logical, intent(in) :: is_right
    character(len=*), intent(in) :: text
    if (is_right) return
    print '(a)', text
    stop 1
  end subroutine need

end program test_stages
