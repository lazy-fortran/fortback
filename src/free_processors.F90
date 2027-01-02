! How many more processes may run beside this one. A build with make, or with fo, hands out the processors of the machine: its
! jobserver is a pipe with one byte for each process that may still begin. Whoever takes a byte gives the same one back later. Other
! builds, such as ninja, start as many compilers as there are processors, so that without a jobserver only idle ones are taken
module free_processors
#ifndef __fortos__
  use, intrinsic :: iso_c_binding, only: c_int, c_size_t, c_long, c_intptr_t, c_ptr, c_loc, c_char, c_null_char, c_funptr, &
    c_f_procpointer
#endif
  implicit none
  private
  public :: take_processors, return_processors

#ifndef __fortos__
  integer, parameter :: most = 64
  character(kind=c_char), target :: bytes(most)      ! that this process holds
  integer :: held = 0
  integer(c_int) :: jobserver = -1

  interface
    function open_unit(name, flags) bind(c, name='open') result(unit)
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: name(*)
      integer(c_int), value :: flags
      integer(c_int) :: unit
    end function open_unit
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
    function readlink(name, place, count) bind(c) result(r)
      import :: c_char, c_size_t
      character(kind=c_char), intent(in) :: name(*)
      character(kind=c_char), intent(out) :: place(*)
      integer(c_size_t), value :: count
      integer(c_size_t) :: r
    end function readlink
    function sysconf(name) bind(c) result(r)
      import :: c_int, c_long
      integer(c_int), value :: name
      integer(c_long) :: r
    end function sysconf
    function dlsym(library, name) bind(c) result(r)
      import :: c_char, c_intptr_t, c_funptr
      integer(c_intptr_t), value :: library
      character(kind=c_char), intent(in) :: name(*)
      type(c_funptr) :: r
    end function dlsym
  end interface

  abstract interface
    function own_host() bind(c) result(r)
      import :: c_int
      integer(c_int) :: r
    end function own_host
    function facts_of_host(host, kind_of_facts, facts, count) bind(c) result(r)
      import :: c_int
      integer(c_int), value :: host, kind_of_facts
      integer(c_int), intent(inout) :: facts(*), count
      integer(c_int) :: r
    end function facts_of_host
  end interface
#endif

contains

  subroutine take_processors(wanted, got)            ! never waits for one
    integer, intent(in) :: wanted
    integer, intent(out) :: got
    got = 0
#ifndef __fortos__
    if (wanted <= 0) return
    if (jobserver < 0) jobserver = jobserver_of(flags_of_make())
    if (jobserver < 0) then
      got = min(wanted, idle_processors())
      return
    end if
    do while (got < wanted .and. held < most)
      if (read_bytes(jobserver, c_loc(bytes(held + 1)), 1_c_size_t) /= 1) exit
      held = held + 1
      got = got + 1
    end do
#endif
  end subroutine take_processors

  subroutine return_processors(count)
    integer, intent(in) :: count
#ifndef __fortos__
    integer :: i
    do i = 1, min(count, held)
      if (write_bytes(jobserver, c_loc(bytes(held)), 1_c_size_t) /= 1) return
      held = held - 1
    end do
#endif
  end subroutine return_processors

#ifndef __fortos__
  function flags_of_make() result(flags)
    character(len=:), allocatable :: flags
    integer :: length
    call get_environment_variable('MAKEFLAGS', length=length)
    allocate (character(len=length) :: flags)
    if (length > 0) call get_environment_variable('MAKEFLAGS', flags)
  end function flags_of_make

  ! --jobserver-auth=fifo:NAME or --jobserver-auth=READ,WRITE with the numbers of two open units, in older versions
  ! --jobserver-fds. A pipe without a name is opened anew, which only Linux allows: this one must not wait, but make may
  function jobserver_of(flags) result(unit)
    character(len=*), intent(in) :: flags
    integer(c_int) :: unit
    character(len=:), allocatable :: value
    character(kind=c_char) :: target_of(5)
    integer :: i
    integer, parameter :: read_and_write = 2
    unit = -1
    i = index(flags, '--jobserver-auth=', back=.true.)
    if (i == 0) i = index(flags, '--jobserver-fds=', back=.true.)
    if (i == 0) return
    value = flags(i + index(flags(i:), '='):)
    value = value(:scan(value//' ', ' ') - 1)
    if (index(value, 'fifo:') == 1) then
      value = value(6:)
    else
      i = index(value, ',')
      if (i < 2 .or. verify(value(:max(i - 1, 1)), '0123456789') > 0) return
      value = '/proc/self/fd/'//value(:i - 1)
      if (readlink(for_c(value), target_of, 5_c_size_t) < 5) return
      if (any(target_of /= ['p', 'i', 'p', 'e', ':'])) return            ! make closed its own, this is some other file
    end if
    unit = open_unit(for_c(value), ior(read_and_write, merge(2048, 4, is_linux())))       ! O_NONBLOCK
  end function jobserver_of

  logical function is_linux()
    inquire (file='/proc/loadavg', exist=is_linux)
  end function is_linux

  function idle_processors() result(count)
    integer :: count, running
    if (is_linux()) then
      running = running_on_linux()
      count = min(allowed_on_linux(), int(sysconf(84_c_int)) - running + 1) - 1           ! _SC_NPROCESSORS_ONLN
    else
      running = running_on_macos()
      count = int(sysconf(58_c_int)) - running - 1
    end if
    count = max(count, 0)
    if (running < 0) count = 0
  end function idle_processors

  function running_on_linux() result(count)          ! processes at this moment, with this one
    integer :: count, unit, status, first
    character(len=80) :: line
    count = -1
    open (newunit=unit, file='/proc/loadavg', action='read', iostat=status)
    if (status /= 0) return
    read (unit, '(a)', iostat=status) line           ! three averages, running/all, a process
    close (unit)
    if (status /= 0) return
    first = index(line(:index(line, '/')), ' ', back=.true.)
    read (line(first + 1:index(line, '/') - 1), *, iostat=status) count
    if (status /= 0) count = -1
  end function running_on_linux

  function allowed_on_linux() result(count)          ! processors for this process, as a batch system may give it only some
    integer :: count, unit, status, i, digit
    character(len=4096) :: line
    count = huge(count)
    open (newunit=unit, file='/proc/self/status', action='read', iostat=status)
    if (status /= 0) return
    do
      read (unit, '(a)', iostat=status) line
      if (status /= 0) exit
      if (index(line, 'Cpus_allowed:') /= 1) cycle
      count = 0
      do i = 14, len_trim(line)
        digit = index('0123456789abcdef', line(i:i)) - 1
        if (digit > 0) count = count + popcnt(digit)
      end do
      exit
    end do
    close (unit)
  end function allowed_on_linux

  function running_on_macos() result(count)          ! the mean of the last seconds
    integer :: count
    procedure(own_host), pointer :: host
    procedure(facts_of_host), pointer :: take_facts
    integer(c_int) :: facts(6), length
    integer(c_intptr_t), parameter :: behind_this_program = -1
    integer(c_int), parameter :: load = 1            ! HOST_LOAD_INFO: first the load of 5 seconds, in thousandths
    count = -1
    call c_f_procpointer(dlsym(behind_this_program, for_c('mach_host_self')), host)
    call c_f_procpointer(dlsym(behind_this_program, for_c('host_statistics')), take_facts)
    if (.not. associated(host) .or. .not. associated(take_facts)) return
    length = size(facts)
    if (take_facts(host(), load, facts, length) == 0) count = nint(facts(1)/1000.0)
  end function running_on_macos

  function for_c(s) result(c)
    character(len=*), intent(in) :: s
    character(kind=c_char) :: c(len(s) + 1)
    integer :: i
    do i = 1, len(s)
      c(i) = s(i:i)
    end do
    c(len(s) + 1) = c_null_char
  end function for_c
#endif

end module free_processors
