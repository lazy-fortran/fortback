! Tables that no program changes: data that begin with the operation `fixed`. A load whose address is known finds its number here
module fixed_data
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to
  use ir, only: code_list, type_bytes, type_is_signed, o_data, o_end_data, o_zeros, o_constant, o_fixed
  implicit none
  private
  public :: note_fixed_data, find_fixed_number, is_fixed, fixed_bytes

  integer, allocatable :: start_of(:), bytes_of(:)   ! for each name: the place in front of its first byte in content
  type(buffer) :: content

contains

  subroutine note_fixed_data(list, names)            ! names: how many there are
    type(code_list), intent(in) :: list
    integer, intent(in) :: names
    integer :: i, name
    call make_room(names)
    name = 0
    do i = 1, list%count - 1
      if (list%op(i)%code == o_data .and. list%op(i + 1)%code == o_fixed) then
        name = list%op(i)%a
        start_of(name) = content%length
        bytes_of(name) = 0
      else if (name > 0) then
        select case (list%op(i)%code)
        case (o_fixed)
        case (o_zeros)
          call put_number(0_int64, int(list%op(i)%n))
        case (o_constant)
          call put_number(list%op(i)%n, type_bytes(list%op(i)%type))
        case default                                 ! at the end, or at an address, which nobody knows here
          bytes_of(name) = content%length - start_of(name)
          name = 0
        end select
      end if
    end do
    if (name > 0) bytes_of(name) = content%length - start_of(name)
  end subroutine note_fixed_data

  subroutine make_room(names)
    integer, intent(in) :: names
    integer, allocatable :: starts(:), sizes(:)
    integer :: i, old
    old = 0
    if (allocated(start_of)) old = size(start_of)
    if (old == 0) call open_buffer(content, 10000)
    if (old > names) return
    allocate (starts(2*names + 2), sizes(2*names + 2))
    do i = 1, size(starts)
      starts(i) = 0
      sizes(i) = 0
    end do
    do i = 1, old
      starts(i) = start_of(i)
      sizes(i) = bytes_of(i)
    end do
    call move_alloc(starts, start_of)
    call move_alloc(sizes, bytes_of)
  end subroutine make_room

  subroutine put_number(n, count)
    integer(int64), intent(in) :: n
    integer, intent(in) :: count
    integer :: i
    do i = 1, count
      if (i <= 8) call put_byte_to(content, int(iand(ishft(n, 8 - 8*i), 255_int64)))
      if (i > 8) call put_byte_to(content, 0)
    end do
  end subroutine put_number

  function fixed_bytes(name) result(bytes)           ! 0: no such table
    integer, intent(in) :: name
    integer(int64) :: bytes
    bytes = 0
    if (.not. allocated(start_of) .or. name <= 0) return
    if (name <= size(start_of)) bytes = int(bytes_of(name), int64)
  end function fixed_bytes

  function is_fixed(name) result(answer)
    integer, intent(in) :: name
    logical :: answer
    answer = fixed_bytes(name) > 0
  end function is_fixed

  subroutine find_fixed_number(name, place, type, n, is_known)           ! place: bytes behind the start of the data
    integer, intent(in) :: name, type
    integer(int64), intent(in) :: place
    integer(int64), intent(out) :: n
    logical, intent(out) :: is_known
    integer :: i, count
    n = 0
    count = type_bytes(type)
    is_known = .false.
    if (.not. allocated(start_of) .or. count == 0 .or. count > 8) return
    if (name <= 0 .or. name > size(start_of)) return
    if (place < 0 .or. place + count > bytes_of(name)) return
    do i = count, 1, -1
      n = ior(ishft(n, 8), int(ichar(content%c(start_of(name) + int(place) + i)), int64))
    end do
    if (type_is_signed(type) .and. count < 8) then
      if (n >= ishft(1_int64, 8*count - 1)) n = n - ishft(1_int64, 8*count)
    end if
    is_known = .true.
  end subroutine find_fixed_number

end module fixed_data
