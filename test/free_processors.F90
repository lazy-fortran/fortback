! The jobserver of make as a pipe with a name: only its bytes are taken, and the same ones come back. Without one, idle processors
program test_free_processors
  use, intrinsic :: iso_c_binding, only: c_int, c_char, c_null_char
  use free_processors, only: take_processors, return_processors
  implicit none
  interface
    function setenv(name, value, overwrite) bind(c) result(r)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: name(*), value(*)
      integer(c_int), value :: overwrite
      integer(c_int) :: r
    end function setenv
  end interface
  character(len=*), parameter :: name = 'free_processors_test.fifo'
  character(len=8) :: left
  integer :: got, more, unit, status

  call set_flags('')
  call take_processors(3, got)
  if (got < 0 .or. got > 3) error stop 'more than wanted without a jobserver'
  call return_processors(got)
  call set_flags(' -j4 --jobserver-auth=-2,-2 -- A=b')
  call take_processors(3, got)
  if (got < 0 .or. got > 3) error stop 'more than wanted with a closed jobserver'
  call return_processors(got)

  call execute_command_line('rm -f '//name//'; mkfifo '//name, exitstat=status)
  if (status /= 0) error stop 'no pipe'
  open (newunit=unit, file=name, access='stream', action='readwrite')    ! holds the bytes while nobody else has the pipe open
  write (unit) 'abc'
  flush (unit)
  call set_flags('k -j4 --jobserver-auth=7,8 --jobserver-auth=fifo:'//name//' -- A=b')
  call take_processors(2, got)
  if (got /= 2) error stop 'two of three bytes'
  call take_processors(4, more)
  if (more /= 1) error stop 'the last byte'
  call take_processors(4, more)
  if (more /= 0) error stop 'nothing is left'
  call return_processors(3)
  call return_processors(1)                          ! it holds none
  write (unit) '.'
  flush (unit)
  read (unit) left(:4)
  close (unit, status='delete')
  if (left(4:4) /= '.' .or. index(left(:3), 'a')*index(left(:3), 'b')*index(left(:3), 'c') == 0) error stop 'other bytes came back'

contains

  subroutine set_flags(flags)
    character(len=*), intent(in) :: flags
    if (setenv('MAKEFLAGS'//c_null_char, flags//c_null_char, 1_c_int) /= 0) error stop 'environment'
  end subroutine set_flags

end program test_free_processors
