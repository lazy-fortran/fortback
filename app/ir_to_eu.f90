! Translates the text form of the intermediate representation into machine code for Intel graphics. The input holds one kernel,
! the output is its instructions and nothing else.
program ir_to_eu
  use buffers, only: buffer, open_buffer, put_text, put_byte_to
  use names, only: name_table, open_names, put_name
  use ir, only: code_list, open_code, operation_name, o_procedure, o_end_procedure
  use ir_text, only: read_ir
  use eu_code, only: is_kernel, write_kernel, no_problem, too_many_values
  implicit none
  external :: put_byte
  type(name_table) :: table
  type(code_list) :: list
  type(buffer) :: code
  integer :: i, first, last, problem
  call open_names(table)
  call open_code(list)
  call read_ir(list, table)
  first = 0
  last = 0
  do i = 1, list%count
    if (list%op(i)%code == o_procedure .and. first == 0) first = i
    if (list%op(i)%code == o_end_procedure .and. last == 0) last = i
  end do
  if (first /= 1 .or. last /= list%count) call reject('the input has to be one procedure')
  if (.not. is_kernel(list, first, last)) call reject('this procedure is no kernel, it has no round')
  call open_buffer(code, 4096)
  call write_kernel(list, first, last, code, problem)
  if (problem == too_many_values) call reject('more values at once than registers')
  if (problem /= no_problem) call reject('no machine code for Intel graphics for the operation ' // &
                                         trim(operation_name(list%op(problem)%code)), problem)
  do i = 1, code%length
    call put_byte(ichar(code%c(i)))
  end do

contains

  subroutine reject(text, place)
    character(len=*), intent(in) :: text
    integer, intent(in), optional :: place           ! number of the operation
    external :: put_error_byte
    type(buffer) :: message
    character(len=12) :: digits
    integer :: k
    call open_buffer(message, 200)
    if (first > 0) call put_name(message, table, list%op(first)%a)
    if (first > 0) call put_text(message, ': ')
    call put_text(message, text)
    if (present(place)) then
      write (digits, '(i0)') place
      call put_text(message, ', number ' // trim(digits))
    end if
    call put_byte_to(message, 10)
    do k = 1, message%length
      call put_error_byte(ichar(message%c(k)))
    end do
    stop 1
  end subroutine reject

end program ir_to_eu
