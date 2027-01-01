! Translates the text form of the intermediate representation into machine code for NVIDIA cards, see docs/nv.md. The input holds
! one kernel, the output is its instructions and nothing else. The number of registers goes to the error output.
program ir_to_nv
  use buffers, only: buffer, open_buffer, put_text, put_byte_to
  use names, only: name_table, open_names, put_name
  use ir, only: code_list, open_code, operation_name, o_procedure, o_end_procedure
  use ir_text, only: read_ir
  use nv_code, only: write_nv_kernel, no_problem, too_many_values
  implicit none
  external :: put_byte
  type(name_table) :: table
  type(code_list) :: list
  type(buffer) :: code
  integer :: i, registers, problem
  call open_names(table)
  call open_code(list)
  call read_ir(list, table)
  if (list%count < 2) call tell('the input has to be one procedure', 0)
  if (list%op(1)%code /= o_procedure .or. count(list%op(:list%count)%code == o_end_procedure) /= 1 .or. &
      list%op(list%count)%code /= o_end_procedure) call tell('the input has to be one procedure', 0)
  call open_buffer(code, 4096)
  call write_nv_kernel(list, 1, list%count, code, registers, problem)
  if (problem == too_many_values) call tell('more values at once than registers', 1)
  if (problem /= no_problem) call tell('no machine code for NVIDIA for the operation ' // &
                                       trim(operation_name(list%op(problem)%code)), problem)
  do i = 1, code%length
    call put_byte(ichar(code%c(i)))
  end do
  call tell('registers', 0, registers)

contains

  subroutine tell(text, place, n)                    ! without n it is an error. place: number of the operation, 0: none
    character(len=*), intent(in) :: text
    integer, intent(in) :: place
    integer, intent(in), optional :: n
    external :: put_error_byte
    type(buffer) :: message
    character(len=12) :: digits
    integer :: k
    call open_buffer(message, 200)
    if (place > 0) call put_name(message, table, list%op(1)%a)
    if (place > 0) call put_text(message, ': ')
    call put_text(message, text)
    write (digits, '(i0)') place
    if (place > 1) call put_text(message, ', number ' // trim(digits))
    if (present(n)) then
      write (digits, '(i0)') n
      call put_text(message, ' ' // trim(digits))
    end if
    call put_byte_to(message, 10)
    do k = 1, message%length
      call put_error_byte(ichar(message%c(k)))
    end do
    if (.not. present(n)) stop 1
  end subroutine tell

end program ir_to_nv
