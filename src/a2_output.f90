! The output for A2: a procedure becomes values, which the passes of the optimiser improve, and then machine code. Data stand
! behind all procedures.
module a2_output
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to, put_text, put_hexadecimal, put_buffer
  use names, only: name_table, put_name
  use ir, only: operation, code_list, type_bytes, o_procedure, o_end_procedure, o_data, o_end_data, o_zeros, o_constant, &
                o_address, o_procedure_address, o_elsewhere, o_fixed
  use fixed_data, only: note_fixed_data
  use a2_lines, only: a2_text, makes_object, label_base, line, empty_place, foreign_name, foreign_count, foreign_rows, &
                      procedure_number, is_empty, foreign_number
  use values, only: open_inlining, close_inlining
  use processor, only: is_arm64
  use optimiser, only: write_procedure
  use workers, only: begin_workers, take_share, give_buffer, end_worker, find_share, take_buffer
  implicit none
  private
  public :: move_data_text, declare_name, leave_out_data
  public :: open_a2, place_empty_data, write_a2, write_unit, close_a2

  logical, allocatable :: is_left_out(:)             ! for each name: data that are written elsewhere
  type(buffer) :: data_text, relocations             ! written behind all procedures
  integer(int64) :: data_bytes
  logical :: in_data
  integer :: procedures                              ! so many are written

  ! Several processes share a program with many procedures. Few of them, because a build translates several files at once
  type(buffer), allocatable :: texts(:), rows(:)     ! of each procedure
  type(buffer) :: all_text, all_rows                 ! in front of them
  integer, parameter :: most_workers = 8
  integer, parameter :: enough_operations = 20000    ! for one more of them, which takes less than 1 ms to start

  ! Large data without any value need not stand in the program. They follow the other data in memory, which is zero there
  integer(int64), parameter :: large = 4096
  integer(int64) :: empty_bytes

contains

  subroutine open_a2()
    call open_buffer(a2_text, 65536)
    call open_buffer(data_text, 65536)
    call open_buffer(relocations, 65536)
    procedures = 0
    label_base = 0
    in_data = .false.
    if (makes_object) return
    call put_text(data_text, ':data_start')
    call put_byte_to(data_text, 10)
    data_bytes = 0
    call put_zeros(8_int64)                          ! the address of the table of operations
    empty_bytes = 0
    call open_buffer(foreign_rows, 1000)
  end subroutine open_a2

  subroutine close_a2()                              ! behind the data stands how much empty memory they need
    integer :: i
    if (makes_object) then
      call put_buffer(a2_text, data_text)
      return
    end if
    call align(8_int64)
    call put_buffer(a2_text, data_text)
    call line(':data_end')
    do i = 1, 8
      call put_hexadecimal(a2_text, ishft(empty_bytes, 8 - 8*i), 2)
      call put_byte_to(a2_text, 32)
    end do
    call put_byte_to(a2_text, 10)
    call line(':relocations')
    call put_buffer(a2_text, relocations)
    call line(':relocations_end')
  end subroutine close_a2

  subroutine declare_name(word, table, name)         ! .global or .weak: for other object files
    character(len=*), intent(in) :: word
    type(name_table), intent(in) :: table
    integer, intent(in) :: name
    call put_text(a2_text, word)
    call put_name(a2_text, table, name)
    call put_byte_to(a2_text, 10)
  end subroutine declare_name

  subroutine move_data_text(out)
    type(buffer), intent(inout) :: out
    call put_buffer(out, data_text)
    data_text%length = 0
  end subroutine move_data_text

  subroutine leave_out_data(table, name)             ! before anything is written
    type(name_table), intent(in) :: table
    integer, intent(in) :: name
    integer :: i
    if (.not. allocated(is_left_out)) then
      allocate (is_left_out(table%count))
      do i = 1, table%count
        is_left_out(i) = .false.
      end do
    end if
    is_left_out(name) = .true.
  end subroutine leave_out_data

  subroutine place_empty_data(list, table)
    type(code_list), intent(in) :: list
    type(name_table), intent(in) :: table
    integer(int64) :: alignment
    integer :: i
    allocate (empty_place(table%count))
    do i = 1, table%count
      empty_place(i) = -1
    end do
    do i = 1, list%count - 2
      if (list%op(i)%code /= o_data .or. list%op(i + 1)%code /= o_zeros .or. list%op(i + 2)%code /= o_end_data) cycle
      if (list%op(i + 1)%n < large) cycle
      alignment = list%op(i)%n
      empty_bytes = alignment*((empty_bytes + alignment - 1)/alignment)
      empty_place(list%op(i)%a) = empty_bytes
      empty_bytes = empty_bytes + list%op(i + 1)%n
    end do
    do i = 1, foreign_count
      empty_place(foreign_name(i)) = -1 - i
    end do
  end subroutine place_empty_data

  subroutine write_a2(list, table)
    type(code_list), intent(in) :: list
    type(name_table), intent(in) :: table
    call note_fixed_data(list, table%count)
    call open_inlining(list, table%count)
    call write_unit(list, 1, list%count, table)
    call close_inlining()
  end subroutine write_a2

  subroutine write_unit(list, first, last, table)    ! one procedure or data, or several
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    type(name_table), intent(in) :: table
    integer, allocatable :: starts(:), ends(:)
    integer :: i, start, count
    logical :: skipped
    count = 0
    do i = first, last
      if (list%op(i)%code == o_procedure) count = count + 1
    end do
    allocate (starts(count), ends(count))
    count = 0
    skipped = .false.
    start = first
    do i = first, last
      if (list%op(i)%code == o_data) in_data = .true.
      if (in_data) then
        if (list%op(i)%code == o_data) skipped = is_empty(list%op(i)%a) .or. foreign_number(list%op(i)%a) > 0
        if (list%op(i)%code == o_data .and. allocated(is_left_out)) skipped = is_left_out(list%op(i)%a)
        if (.not. skipped .and. makes_object) call write_object_data(list%op(i), table)
        if (.not. skipped .and. .not. makes_object) call write_data(list%op(i), table)
      else if (list%op(i)%code == o_procedure) then
        start = i
      else if (list%op(i)%code == o_end_procedure) then
        if (list%op(start + 1)%code /= o_elsewhere) then
          count = count + 1
          starts(count) = start
          ends(count) = i
        end if
      end if
      if (list%op(i)%code == o_end_data) in_data = .false.
    end do
    if (last - first < enough_operations .or. count < 2) then
      do i = 1, count
        procedure_number = procedures + i
        call write_procedure(list, starts(i), ends(i), table)
      end do
    else
      call write_together(list, starts, ends, count, table)
    end if
    procedures = procedures + count
  end subroutine write_unit

  !> Each worker writes the next procedure into a text of its own. These follow each other as if one had written them
  subroutine write_together(list, starts, ends, count, table)
    type(code_list), intent(in) :: list
    integer, intent(in) :: starts(:), ends(:), count
    type(name_table), intent(in) :: table
    integer :: i, k, own, workers, operations
    if (allocated(texts)) deallocate (texts, rows)     ! they are empty
    allocate (texts(count), rows(count))
    call move_text(a2_text, all_text)
    call move_text(foreign_rows, all_rows)
    operations = ends(count) - starts(1)
    call begin_workers(min(most_workers, 1 + operations/enough_operations), count, own, workers)
    do
      call take_share(i)
      if (i == 0) exit
      call open_buffer(a2_text, 65536)
      call open_buffer(foreign_rows, 1000)
      procedure_number = procedures + i
      call write_procedure(list, starts(i), ends(i), table)
      if (own > 0) then
        call give_buffer(a2_text)
        call give_buffer(foreign_rows)
      else
        call move_text(a2_text, texts(i))
        call move_text(foreign_rows, rows(i))
      end if
    end do
    if (own > 0) call end_worker()
    do k = 1, workers - 1
      do
        call find_share(k, i)
        if (i == 0) exit
        call take_buffer(k, texts(i))
        call take_buffer(k, rows(i))
      end do
    end do
    call move_text(all_text, a2_text)
    call move_text(all_rows, foreign_rows)
    do i = 1, count
      call put_buffer(a2_text, texts(i))
      deallocate (texts(i)%c)
      if (rows(i)%length > 0) call put_buffer(foreign_rows, rows(i))
      deallocate (rows(i)%c)
    end do
  end subroutine write_together

  subroutine move_text(from, to)
    type(buffer), intent(inout) :: from, to
    to%length = 0
    if (.not. allocated(from%c)) return                ! there are no rows for an object file
    call move_alloc(from%c, to%c)
    to%length = from%length
    from%length = 0
  end subroutine move_text

  ! ------ Data

  subroutine align(bytes)
    integer(int64), intent(in) :: bytes
    if (mod(data_bytes, bytes) /= 0) call put_zeros(bytes - mod(data_bytes, bytes))
  end subroutine align

  subroutine put_zeros(count)
    integer(int64), intent(in) :: count
    integer(int64) :: left
    left = count
    do while (is_arm64 .and. left > 0 .and. mod(data_bytes, 4_int64) /= 0)     ! A2 has the statement at multiples of 4 only
      call put_text(data_text, '00 ')
      data_bytes = data_bytes + 1
      left = left - 1
    end do
    if (left < count) call put_byte_to(data_text, 10)
    if (left == 0) return
    call put_text(data_text, 'zeros ')
    call put_hexadecimal(data_text, left, 0)
    call put_byte_to(data_text, 10)
    data_bytes = data_bytes + left
  end subroutine put_zeros

  subroutine write_data(op, table)
    type(operation), intent(in) :: op
    type(name_table), intent(in) :: table
    integer :: i
    if (op%code == o_fixed) return
    select case (op%code)
    case (o_data)
      call align(op%n)
      if (is_arm64) call align(4_int64)              ! as A2 does with each name
      call put_text(data_text, ':')
      call put_name(data_text, table, op%a)
    case (o_zeros)
      call put_zeros(op%n)
      return
    case (o_constant)
      do i = 1, type_bytes(op%type)
        call put_hexadecimal(data_text, ishft(op%n, 8 - 8*i), 2)
        call put_byte_to(data_text, 32)
      end do
      data_bytes = data_bytes + type_bytes(op%type)
    case (o_address, o_procedure_address)            ! the start of the program puts the address here: distance, number
      call put_text(data_text, '>')
      call put_name(data_text, table, op%a)
      call put_byte_to(data_text, 10)                ! A2 takes nothing else in the line of a distance
      do i = 1, 4
        call put_byte_to(data_text, 32)
        call put_hexadecimal(data_text, ishft(op%n, 8 - 8*i), 2)
      end do
      do i = 1, 4
        call put_hexadecimal(relocations, ishft(data_bytes, 8 - 8*i), 2)
        call put_byte_to(relocations, 32)
      end do
      if (op%code == o_address) then
        call put_text(relocations, '01 00 00 00')
      else
        call put_text(relocations, '00 00 00 00')
      end if
      call put_byte_to(relocations, 10)
      data_bytes = data_bytes + 8
    end select
    call put_byte_to(data_text, 10)
  end subroutine write_data

  subroutine write_object_data(op, table)
    type(operation), intent(in) :: op
    type(name_table), intent(in) :: table
    integer :: i
    if (op%code == o_fixed) return
    select case (op%code)
    case (o_data)
      call put_text(data_text, '.data ')
      call put_name(data_text, table, op%a)
      call put_byte_to(data_text, 32)
      call put_hexadecimal(data_text, op%n, 0)
    case (o_end_data)
      call put_text(data_text, '.end')
    case (o_zeros)
      if (op%n == 0) return
      call put_text(data_text, 'zeros ')
      call put_hexadecimal(data_text, op%n, 0)
    case (o_constant)
      do i = 1, type_bytes(op%type)
        call put_hexadecimal(data_text, ishft(op%n, 8 - 8*i), 2)
        call put_byte_to(data_text, 32)
      end do
    case (o_address, o_procedure_address)
      call put_text(data_text, '.word ')
      call put_name(data_text, table, op%a)
      call put_byte_to(data_text, 32)
      call put_hexadecimal(data_text, op%n, 0)
    end select
    call put_byte_to(data_text, 10)
  end subroutine write_object_data

end module a2_output
