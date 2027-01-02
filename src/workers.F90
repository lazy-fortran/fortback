! A program with many procedures is work for several processes: copies of this one, which take the next procedure from a pipe and
! write its text to a file without a name. Processes because all passes keep their state in module variables, which each thread would
! need on its own, and because on macOS such variables of threads take most of the time. Where there is no fork, as on FortOS, the
! process does everything itself. ffc/chain/workers.f90 does so, too, for a compiler without calls of C.
module workers
  use, intrinsic :: iso_c_binding, only: c_int, c_size_t, c_long, c_ptr, c_loc, c_char, c_null_char
  use buffers, only: buffer, open_buffer
  use free_processors, only: take_processors, return_processors
  implicit none
  private
  public :: begin_workers, take_share, give_buffer, end_worker, find_share, take_buffer

  integer, parameter :: most = 64
  integer(c_int) :: process(most), files(most)
  integer(c_int) :: ways(2)                          ! the pipe with the numbers of all shares
  integer :: own                                     ! 0: the process that began the others
  integer :: workers_count, last_share, shares
  logical :: is_waited_for(most)

#ifndef __fortos__
  interface
    function fork() bind(c) result(r)
      import :: c_int
      integer(c_int) :: r
    end function fork
    function pipe(ends) bind(c) result(r)
      import :: c_int
      integer(c_int), intent(out) :: ends(2)
      integer(c_int) :: r
    end function pipe
    function read_bytes(unit, place, count) bind(c, name='read') result(r)
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: unit
      type(c_ptr), value :: place
      integer(c_size_t), value :: count
      integer(c_size_t) :: r
    end function read_bytes
    function write_bytes(unit, place, count) bind(c, name='write') result(r)
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: unit
      type(c_ptr), value :: place
      integer(c_size_t), value :: count
      integer(c_size_t) :: r
    end function write_bytes
    function lseek(unit, place, start) bind(c) result(r)
      import :: c_int, c_long
      integer(c_int), value :: unit, start
      integer(c_long), value :: place
      integer(c_long) :: r
    end function lseek
    function close_unit(unit) bind(c, name='close') result(r)
      import :: c_int
      integer(c_int), value :: unit
      integer(c_int) :: r
    end function close_unit
    function mkstemp(name) bind(c) result(unit)
      import :: c_int, c_char
      character(kind=c_char), intent(inout) :: name(*)
      integer(c_int) :: unit
    end function mkstemp
    function unlink(name) bind(c) result(r)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: name(*)
      integer(c_int) :: r
    end function unlink
    function waitpid(number, status, options) bind(c) result(r)
      import :: c_int
      integer(c_int), value :: number, options
      integer(c_int), intent(out) :: status
      integer(c_int) :: r
    end function waitpid
    subroutine end_at_once(status) bind(c, name='_exit')
      import :: c_int
      integer(c_int), value :: status
    end subroutine end_at_once
  end interface
#endif

contains

  subroutine begin_workers(wanted, share_count, number, count)           ! the shares are 1 to share_count
    integer, intent(in) :: wanted, share_count
    integer, intent(out) :: number, count                                ! which worker this is, 0 to count - 1
    own = 0
    workers_count = 1
    last_share = 0
    shares = share_count
#ifndef __fortos__
    if (wanted > 1 .and. share_count <= 4000) call copy_process(wanted)  ! the pipe holds so many numbers before anyone reads
#endif
    number = own
    count = workers_count
  end subroutine begin_workers

#ifndef __fortos__
  subroutine copy_process(wanted)
    integer, intent(in) :: wanted
    integer :: free
    call take_processors(min(wanted, most) - 1, free)
    if (free == 0) return
    call copy_to_free_ones(free)
    if (own == 0) call return_processors(free + 1 - workers_count)       ! for those that could not begin
  end subroutine copy_process

  subroutine copy_to_free_ones(free)
    integer, intent(in) :: free
    integer(c_int), target :: k
    integer(c_int) :: ignored
    if (pipe(ways) /= 0) return
    do k = 1, shares
      if (write_bytes(ways(2), c_loc(k), 4_c_size_t) /= 4) stop 1
    end do
    ignored = close_unit(ways(2))
    do k = 1, free
      files(k) = nameless_file()
      if (files(k) < 0) return
      process(k) = fork()
      if (process(k) < 0) return
      if (process(k) == 0) then
        own = k
        return
      end if
      is_waited_for(k) = .false.
      workers_count = k + 1
    end do
  end subroutine copy_to_free_ones

  function nameless_file() result(unit)
    integer(c_int) :: unit, ignored
    character(kind=c_char) :: name(16)
    name = transfer('/tmp/ffc-XXXXXX'//c_null_char, name)
    unit = mkstemp(name)
    if (unit >= 0) ignored = unlink(name)
  end function nameless_file

  subroutine give_number(n)
    integer, intent(in) :: n
    integer(c_int), target :: k
    k = n
    if (write_bytes(files(own), c_loc(k), 4_c_size_t) /= 4) call end_at_once(1_c_int)
  end subroutine give_number

  subroutine take_number(unit, n)
    integer(c_int), intent(in) :: unit
    integer, intent(out) :: n                        ! 0 at the end
    integer(c_int), target :: k
    n = 0
    if (read_bytes(unit, c_loc(k), 4_c_size_t) == 4) n = k
  end subroutine take_number
#endif

  subroutine take_share(i)                           ! 0: none is left
    integer, intent(out) :: i
    i = 0
    if (workers_count == 1 .and. own == 0) then
      if (last_share == shares) return
      last_share = last_share + 1
      i = last_share
      return
    end if
#ifndef __fortos__
    call take_number(ways(1), i)
    if (own > 0 .and. i > 0) call give_number(i)
#endif
  end subroutine take_share

  subroutine give_buffer(b)                          ! a part of the result for the last share
    type(buffer), intent(in), target :: b
#ifndef __fortos__
    call give_number(b%length)
    if (write_bytes(files(own), c_loc(b%c), int(b%length, c_size_t)) /= b%length) call end_at_once(1_c_int)
#endif
  end subroutine give_buffer

  subroutine end_worker()
#ifndef __fortos__
    call end_at_once(0_c_int)
#endif
  end subroutine end_worker

  subroutine find_share(worker, i)                   ! the next one that this worker did, 0: no more
    integer, intent(in) :: worker
    integer, intent(out) :: i
#ifndef __fortos__
    integer(c_int) :: status
    if (.not. is_waited_for(worker)) then
      if (waitpid(process(worker), status, 0_c_int) /= process(worker) .or. status /= 0) then
        call return_processors(workers_count - worker)
        stop 1
      end if
      call return_processors(1)
      if (lseek(files(worker), 0_c_long, 0_c_int) /= 0) stop 1
      is_waited_for(worker) = .true.
    end if
    call take_number(files(worker), i)
    if (i == 0) status = close_unit(files(worker))
#else
    i = 0
#endif
  end subroutine find_share

  subroutine take_buffer(worker, b)                  ! the parts in the order in which the worker gave them
    integer, intent(in) :: worker
    type(buffer), intent(inout), target :: b
#ifndef __fortos__
    integer :: length
    call take_number(files(worker), length)
    call open_buffer(b, length + 1)
    if (read_bytes(files(worker), c_loc(b%c), int(length, c_size_t)) /= length) stop 1
    b%length = length
#endif
  end subroutine take_buffer

end module workers
