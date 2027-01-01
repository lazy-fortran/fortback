! Files of IR text translated within a test. The programs read and write bytes one by one, here they come from a text and go into another.
module translated_files
  use names, only: name_table, open_names
  use buffers, only: buffer, open_buffer
  use ir, only: code_list, open_code
  use ir_text, only: read_ir
  use a2_lines, only: a2_text
  use a2_output, only: open_a2, write_a2, close_a2
  use eu_code, only: write_kernel, no_problem
  use nv_code, only: write_nv_kernel
  implicit none
  private
  public :: a2_of, a2_of_text, kernel_code, kernel_problem, translate_for_nvidia, nv_problem, file_content, next_byte

  character(len=:), allocatable :: input
  integer :: place = 0

contains

  function file_content(name) result(content)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: content
    integer :: file, bytes
    open (newunit=file, file=name, access='stream', form='unformatted', status='old', action='read')
    inquire (file, size=bytes)
    allocate (character(len=bytes) :: content)
    read (file) content
    close (file)
  end function file_content

  subroutine next_byte(byte)
    integer, intent(out) :: byte
    byte = -1
    if (place == len(input)) return
    place = place + 1
    byte = ichar(input(place:place))
  end subroutine next_byte

  subroutine read_text(text, list, table)
    character(len=*), intent(in) :: text
    type(code_list), intent(inout) :: list
    type(name_table), intent(inout) :: table
    input = text
    place = 0
    call open_names(table)
    call open_code(list)
    call read_ir(list, table)
  end subroutine read_text

  function text_in(b) result(text)
    type(buffer), intent(in) :: b
    character(len=:), allocatable :: text
    text = repeat(' ', b%length)
    if (b%length > 0) text = transfer(b%c(:b%length), text)
  end function text_in

  function a2_of(name) result(text)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: text
    text = a2_of_text(file_content(name))
  end function a2_of

  function a2_of_text(program_text) result(text)
    character(len=*), intent(in) :: program_text
    character(len=:), allocatable :: text
    type(code_list) :: list
    type(name_table) :: table
    call read_text(program_text, list, table)
    call open_a2()
    call write_a2(list, table)
    call close_a2()
    text = text_in(a2_text)
  end function a2_of_text

  subroutine translate_kernel(text, code, problem)
    character(len=*), intent(in) :: text
    type(buffer), intent(inout) :: code
    integer, intent(out) :: problem
    type(code_list) :: list
    type(name_table) :: table
    call read_text(text, list, table)
    call open_buffer(code, 4096)
    call write_kernel(list, 1, list%count, code, problem)
  end subroutine translate_kernel

  function kernel_code(name) result(bytes)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: bytes
    type(buffer) :: code
    integer :: problem
    call translate_kernel(file_content(name), code, problem)
    if (problem /= no_problem) error stop 'no machine code for a kernel'
    bytes = text_in(code)
  end function kernel_code

  function kernel_problem(text) result(problem)
    character(len=*), intent(in) :: text
    integer :: problem
    type(buffer) :: code
    call translate_kernel(text, code, problem)
  end function kernel_problem

  subroutine translate_nv_kernel(text, code, registers, problem)
    character(len=*), intent(in) :: text
    type(buffer), intent(inout) :: code
    integer, intent(out) :: registers, problem
    type(code_list) :: list
    type(name_table) :: table
    call read_text(text, list, table)
    call open_buffer(code, 4096)
    call write_nv_kernel(list, 1, list%count, code, registers, problem)
  end subroutine translate_nv_kernel

  subroutine translate_for_nvidia(name, bytes, registers)
    character(len=*), intent(in) :: name
    character(len=:), allocatable, intent(out) :: bytes
    integer, intent(out) :: registers
    type(buffer) :: code
    integer :: problem
    call translate_nv_kernel(file_content(name), code, registers, problem)
    if (problem /= no_problem) error stop 'no machine code for a kernel on NVIDIA'
    bytes = text_in(code)
  end subroutine translate_for_nvidia

  function nv_problem(text) result(is_refused)
    character(len=*), intent(in) :: text
    logical :: is_refused
    type(buffer) :: code
    integer :: registers, problem
    call translate_nv_kernel(text, code, registers, problem)
    is_refused = problem /= no_problem
  end function nv_problem

end module translated_files

subroutine get_byte(byte)
  use translated_files, only: next_byte
  implicit none
  integer, intent(out) :: byte
  call next_byte(byte)
end subroutine get_byte

subroutine put_byte(byte)                            ! no test writes to the output of the programs
  implicit none
  integer, intent(in) :: byte
  error stop 'a byte for the output'
  print *, byte
end subroutine put_byte

subroutine put_error_byte(byte)
  use, intrinsic :: iso_fortran_env, only: error_unit
  implicit none
  integer, intent(in) :: byte
  if (byte == 10) write (error_unit, '(a)') ''
  if (byte /= 10) write (error_unit, '(a)', advance='no') achar(byte)
end subroutine put_error_byte
