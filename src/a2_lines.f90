! Lines in the language of A2: labels, and addresses of data and procedures.
module a2_lines
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to, put_text, put_decimal, put_hexadecimal, put_part
  use names, only: name_table, put_name
  use ir, only: o_address
  implicit none
  private
  public :: open_aside, close_aside, put_asides
  public :: a2_text, is_library, makes_object, labels, label_base, procedure_number, line, put_label, write_address
  public :: empty_place, foreign_limit, foreign_name, foreign_label, foreign_count, foreign_offset, has_underscore, &
            foreign_rows, foreign_uses, is_empty, foreign_number, distance_behind_data, add_foreign_data

  type(buffer) :: a2_text                            ! the output
  type(buffer) :: aside_text                         ! what stands behind the procedure, because it rarely runs
  integer :: aside_start                             ! of the lines that go there
  logical :: is_library = .false.                    ! labels and names differ from those of a program
  logical :: makes_object = .false.                  ! the text is for object_writer.f90, which has more statements
  integer :: labels, label_base                      ! labels made in this procedure, first label of the present list
  integer :: procedure_number = 0                    ! of the one that is written. From the second on, it is a part of each label

  ! Large data without any value stand behind the others, see place_empty_data
  integer(int64), allocatable :: empty_place(:)      ! for each name: distance from the end of the other data, -1: not such data

  ! Variables that a file of C defines. empty_place = -1 - number
  integer, parameter :: foreign_limit = 1000
  integer :: foreign_name(foreign_limit), foreign_label(foreign_limit), foreign_count = 0      ! data here, name in C
  integer(int64) :: foreign_offset(foreign_limit)    ! where the variable begins in the data
  logical :: has_underscore(foreign_limit)           ! behind the name in C
  type(buffer) :: foreign_rows                       ! places for the object file, as in c_calls
  integer :: foreign_uses
  !$omp threadprivate(aside_text, aside_start)
  !$omp threadprivate(a2_text, labels, procedure_number, foreign_rows, foreign_uses)

contains

  function distance_behind_data(name) result(distance)        ! -1: the data with this name stand in the program
    integer, intent(in) :: name
    integer(int64) :: distance
    distance = -1
    if (is_empty(name)) distance = empty_place(name)
  end function distance_behind_data

  subroutine line(text)
    character(len=*), intent(in) :: text
    call put_text(a2_text, text)
    call put_byte_to(a2_text, 10)
  end subroutine line

  subroutine open_aside()                            ! the lines from here to close_aside stand behind the procedure
    aside_start = a2_text%length + 1
  end subroutine open_aside

  subroutine close_aside()
    if (.not. allocated(aside_text%c)) call open_buffer(aside_text, 4096)
    call put_part(aside_text, a2_text, aside_start, (a2_text%length))
    a2_text%length = aside_start - 1
  end subroutine close_aside

  subroutine put_asides()
    if (.not. allocated(aside_text%c)) return
    call put_part(a2_text, aside_text, 1, (aside_text%length))
    aside_text%length = 0
  end subroutine put_asides

  subroutine put_label(word, n)
    character(len=*), intent(in) :: word
    integer, intent(in) :: n
    call put_text(a2_text, word)
    call put_decimal(a2_text, int(n, int64))
    call put_procedure_number(a2_text)
    if (is_library) call put_text(a2_text, 'x')
    call put_byte_to(a2_text, 10)
  end subroutine put_label

  subroutine put_procedure_number(out)               ! behind numbers that begin anew with each procedure
    type(buffer), intent(inout) :: out
    if (procedure_number == 1) return
    call put_text(out, '.')
    call put_decimal(out, int(procedure_number, int64))
  end subroutine put_procedure_number

  function is_empty(name) result(answer)
    integer, intent(in) :: name
    logical :: answer
    answer = .false.
    if (allocated(empty_place)) answer = empty_place(name) >= 0
  end function is_empty

  subroutine add_foreign_data(name, label, offset, ends_with_underscore)
    integer, intent(in) :: name, label
    integer(int64), intent(in) :: offset
    logical, intent(in) :: ends_with_underscore
    foreign_count = foreign_count + 1
    foreign_name(foreign_count) = name
    foreign_label(foreign_count) = label
    foreign_offset(foreign_count) = offset
    has_underscore(foreign_count) = ends_with_underscore
  end subroutine add_foreign_data

  function foreign_number(name) result(i)            ! 0: the program has these data
    integer, intent(in) :: name
    integer :: i
    i = 0
    if (.not. allocated(empty_place)) return
    if (empty_place(name) < -1) i = int(-1 - empty_place(name))
  end function foreign_number

  ! Writes the address of data or a procedure + n into register r, 0 to 15 as in the instructions. t6 = r14 is the distance from
  ! the data in the program, which cannot be changed, to their copy in memory
  subroutine write_address(r, code, name, n, table)
    integer, intent(in) :: r, code, name
    integer(int64), intent(in) :: n
    type(name_table), intent(in) :: table
    integer(int64) :: more
    integer :: k, high
    logical :: is_moved
    high = r/8                                       ! registers from r8 have another first byte
    more = n
    k = foreign_number(name)
    is_moved = code == o_address .and. .not. makes_object
    if (k > 0) then
      call put_hexadecimal(a2_text, int(72 + 4*high, int64), 2)          ! mov r, [rip + place in the table of the linker]
      call put_text(a2_text, ' 8b ')
      call put_hexadecimal(a2_text, int(5 + 8*iand(r, 7), int64), 2)
      call put_byte_to(a2_text, 10)
      call write_foreign_place(k, table)
      more = more - foreign_offset(k)
      is_moved = .false.
    else if (makes_object) then
      call put_text(a2_text, 'address_in ')
      call put_hexadecimal(a2_text, int(r, int64), 0)
      call put_byte_to(a2_text, 32)
      call put_name(a2_text, table, name)
      call put_byte_to(a2_text, 10)
    else
      call put_hexadecimal(a2_text, int(72 + 4*high, int64), 2)          ! lea r, [rip + name]
      call put_text(a2_text, ' 8d ')
      call put_hexadecimal(a2_text, int(5 + 8*iand(r, 7), int64), 2)
      call put_text(a2_text, ' >')
      if (is_empty(name)) then
        call put_text(a2_text, 'data_end')
        more = more + empty_place(name)
      else
        call put_name(a2_text, table, name)
      end if
      call put_byte_to(a2_text, 10)
    end if
    if (.not. is_moved .and. more == 0) return
    if (is_moved) then                               ! lea r, [r + r14 + more]
      call put_hexadecimal(a2_text, int(74 + 5*high, int64), 2)
      call put_text(a2_text, ' 8d ')
      call put_hexadecimal(a2_text, int(132 + 8*iand(r, 7), int64), 2)
      call put_byte_to(a2_text, 32)
      call put_hexadecimal(a2_text, int(48 + iand(r, 7), int64), 2)
    else                                             ! add r, more
      call put_hexadecimal(a2_text, int(72 + high, int64), 2)
      call put_text(a2_text, ' 81 ')
      call put_hexadecimal(a2_text, int(192 + iand(r, 7), int64), 2)
    end if
    do k = 1, 4
      call put_byte_to(a2_text, 32)
      call put_hexadecimal(a2_text, ishft(more, 8 - 8*k), 2)
    end do
    call put_byte_to(a2_text, 10)
  end subroutine write_address

  subroutine write_foreign_place(i, table)           ! the linker writes the distance there
    integer, intent(in) :: i
    type(name_table), intent(in) :: table
    foreign_uses = foreign_uses + 1
    call put_text(a2_text, ':foreign_data.')
    call put_decimal(a2_text, int(foreign_uses, int64))
    call put_procedure_number(a2_text)
    call put_byte_to(a2_text, 10)
    call line('00 00 00 00')
    call put_text(foreign_rows, '01 >foreign_data.')
    call put_decimal(foreign_rows, int(foreign_uses, int64))
    call put_procedure_number(foreign_rows)
    call put_text(foreign_rows, ' "')
    call put_name(foreign_rows, table, foreign_label(i))
    if (has_underscore(i)) call put_text(foreign_rows, '_')
    call put_text(foreign_rows, '" 00')
    call put_byte_to(foreign_rows, 10)
  end subroutine write_foreign_place

end module a2_lines
