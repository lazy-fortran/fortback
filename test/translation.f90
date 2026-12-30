! A2 of test/control.ir equals the regression golden, written with the first optimiser, for which the IR test of ffc ran the same
! program with the expected output. It changes only with a stated reason. What has no machine code is refused.
program test_translation
  use translated_files, only: a2_of, a2_of_text, kernel_problem, file_content
  use eu_code, only: no_problem
  use processor, only: is_arm64
  implicit none
  character(len=1000) :: program_name, choice
  character(len=:), allocatable :: text
  integer :: place, status
  call get_command_argument(1, choice)
  if (choice == 'kernel_as_a2') then
    text = a2_of('test/kernels/sum.ir')
    stop
  end if
  if (choice == 'many_procedures') then
    write (*, '(a)', advance='no') a2_of_text(many_procedures())
    stop
  end if
  if (a2_of('test/control.ir') /= file_content('test/control.a2.golden')) error stop 'other A2 than the golden'

  ! Written on 30 December 2026, when this program had the expected output in qemu-aarch64 and LLVM disassembled every instruction
  if (a2_of_text('target aarch64'//new_line('a')//file_content('test/control.ir')) /= &
      file_content('test/control.aarch64.a2.golden')) error stop 'other A2 for ARM64 than the golden'
  is_arm64 = .false.

  text = file_content('test/kernels/sum.ir')
  if (kernel_problem(text) /= no_problem) error stop 'the sum has no machine code'
  place = index(text, 'add f32')
  text = text(:place - 1) // 'divide f32' // text(place + 7:)
  if (kernel_problem(text) == no_problem) error stop 'a quotient has no machine code for Intel graphics, but none is missing'

  call get_command_argument(0, program_name)         ! refusing ends the program, so another one does it
  call execute_command_line(trim(program_name) // ' kernel_as_a2 2> /dev/null', exitstat=status)
  if (status /= 1) error stop 'a kernel became A2 for the processor'

  ! With several threads the text is the same as with one
  call execute_command_line('OMP_THREAD_LIMIT=1 '//trim(program_name)//' many_procedures > build/one_thread.a2', exitstat=status)
  if (status /= 0) error stop 'many procedures are not translated by one thread'
  if (a2_of_text(many_procedures()) /= file_content('build/one_thread.a2')) error stop 'several threads write another A2 than one'
  print '(a)', 'A2 as the golden, the same from several threads, and what has no machine code is refused'

contains

  function many_procedures() result(text)            ! enough for several threads: a letter for each number, again and again
    character(len=:), allocatable :: text
    character(len=:), allocatable :: control, one
    character(len=12) :: number
    integer, parameter :: count = 1500
    integer :: first, last, i, length
    control = file_content('test/control.ir')
    first = index(control, 'procedure name_of')
    last = first + index(control(first:), 'end_procedure') + len('end_procedure') - 1
    one = control(first + len('procedure name_of'):last)
    allocate (character(len=count*(len('procedure name_') + len(number) + len(one))) :: text)
    length = 0
    do i = 1, count
      write (number, '(i0)') i
      last = length + len('procedure name_') + len_trim(number) + len(one)
      text(length + 1:last) = 'procedure name_'//trim(number)//one
      length = last
    end do
    text = text(:length)
  end function many_procedures
end program test_translation
