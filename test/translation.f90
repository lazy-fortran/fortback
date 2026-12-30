! A2 of test/control.ir equals the regression golden, written with the first optimiser, for which the IR test of ffc ran the same
! program with the expected output. It changes only with a stated reason. What has no machine code is refused.
program test_translation
  use translated_files, only: a2_of, kernel_problem, file_content
  use eu_code, only: no_problem
  implicit none
  character(len=1000) :: program_name, choice
  character(len=:), allocatable :: text
  integer :: place, status
  call get_command_argument(1, choice)
  if (choice == 'kernel_as_a2') then
    text = a2_of('test/kernels/sum.ir')
    stop
  end if
  if (a2_of('test/control.ir') /= file_content('test/control.a2.golden')) error stop 'other A2 than the golden'

  text = file_content('test/kernels/sum.ir')
  if (kernel_problem(text) /= no_problem) error stop 'the sum has no machine code'
  place = index(text, 'add f32')
  text = text(:place - 1) // 'divide f32' // text(place + 7:)
  if (kernel_problem(text) == no_problem) error stop 'a quotient has no machine code for Intel graphics, but none is missing'

  call get_command_argument(0, program_name)         ! refusing ends the program, so another one does it
  call execute_command_line(trim(program_name) // ' kernel_as_a2 2> /dev/null', exitstat=status)
  if (status /= 1) error stop 'a kernel became A2 for the processor'
  print '(a)', 'A2 as the golden, and what has no machine code is refused'
end program test_translation
