! A short copy from or to a variable becomes loads and stores of the parts that the procedure uses, such as the two of a complex
! number. The parts can then become values, and nothing waits for memory that was written in other sizes.
module copies
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, t_none, t_u8, t_u16, t_u32, t_u64, o_constant, o_local, o_load, o_store, o_add, &
                o_copy_memory, o_clear_memory
  use values, only: code_of, type_of, x_of, y_of, z_of, n_of, a_of, fact_of, next_of, first_of, variables, variable_offset, &
                    make_value, link_before, unlink, final_value, is_constant, grow, grow_long, whole_type
  use edges, only: sequence, reached_count
  implicit none
  private
  public :: split_short_copies

  integer, parameter :: most_parts = 24
  integer(int64), parameter :: longest = 128
  integer :: parts
  integer, allocatable :: first_part(:), next_part(:), part_type(:)          ! of each variable
  integer(int64), allocatable :: part_place(:)
  integer :: count                                   ! of the present copy, in the order of their places
  integer(int64) :: place(most_parts)
  integer :: type(most_parts)
  !$omp threadprivate(parts, first_part, next_part, part_type, part_place, count, place, type)

contains

  subroutine split_short_copies(is_final, is_changed)   ! is_final: no address becomes known any more
    logical, intent(in) :: is_final
    logical, intent(out) :: is_changed
    integer :: turn, i, v, next
    logical :: is_split, is_last
    is_changed = .false.
    if (.not. has_copies()) return
    call find_parts()
    is_last = .false.
    do turn = 1, 10                                  ! a copy tells the parts of one variable to another one
      is_split = .false.
      do i = 1, reached_count
        v = first_of(sequence(i))
        do while (v > 0)
          next = next_of(v)
          if (code_of(v) == o_copy_memory .or. code_of(v) == o_clear_memory) then
            if (can_split(v, is_last, is_final)) then
              call split_copy(v)
              is_split = .true.
            end if
          end if
          v = next
        end do
      end do
      if (is_split) is_changed = .true.
      if (is_last) exit
      if (.not. is_split) is_last = .true.
    end do
  end subroutine split_short_copies

  function has_copies() result(answer)
    logical :: answer
    integer :: i, v
    answer = .true.
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == o_copy_memory .or. code_of(v) == o_clear_memory) return
        v = next_of(v)
      end do
    end do
    answer = .false.
  end function has_copies

  function variable_at(address) result(k)            ! 0: none that is known
    integer, intent(in) :: address
    integer :: k
    k = 0
    if (code_of(address) == o_local) k = a_of(address)
  end function variable_at

  subroutine find_parts()
    integer :: i, v
    parts = 0
    call grow(first_part, variables + 1)
    do i = 1, variables
      first_part(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == o_load .or. code_of(v) == o_store) call note_part(final_value(x_of(v)), n_of(v), type_of(v))
        v = next_of(v)
      end do
    end do
  end subroutine find_parts

  subroutine note_part(address, n, its_type)
    integer, intent(in) :: address, its_type
    integer(int64), intent(in) :: n
    integer(int64) :: at
    integer :: k, p
    k = variable_at(address)
    if (k == 0) return
    at = n_of(address) + n - variable_offset(k)
    p = first_part(k)
    do while (p > 0)
      if (part_place(p) == at .and. type_bytes(part_type(p)) == type_bytes(its_type)) return
      p = next_part(p)
    end do
    parts = parts + 1
    call grow(next_part, parts)
    call grow(part_type, parts)
    call grow_long(part_place, parts)
    next_part(parts) = first_part(k)
    part_type(parts) = its_type
    part_place(parts) = at
    first_part(k) = parts
  end subroutine note_part

  function is_unknown(address) result(answer)        ! what a variable holds can still turn out to be the address of another one
    integer, intent(in) :: address
    logical :: answer
    integer :: x
    x = address
    if (code_of(x) == o_add) x = final_value(x_of(x))
    answer = .false.
    if (code_of(x) == o_load) answer = variable_at(final_value(x_of(x))) > 0
  end function is_unknown

  ! Into the parts place and type. is_last: also if none of them is known
  function can_split(v, is_last, is_final) result(answer)
    integer, intent(in) :: v
    logical, intent(in) :: is_last, is_final
    logical :: answer, is_known, has_variable
    integer :: size_value, to, from
    integer(int64) :: bytes
    answer = .false.
    if (code_of(v) == o_copy_memory) size_value = final_value(z_of(v))
    if (code_of(v) == o_clear_memory) size_value = final_value(y_of(v))
    if (.not. is_constant(size_value)) return
    bytes = n_of(size_value)
    if (bytes < 1 .or. bytes > longest) return
    to = final_value(x_of(v))
    from = 0
    if (code_of(v) == o_copy_memory) from = final_value(y_of(v))
    if (.not. is_final) then
      if (is_unknown(to)) return
      if (from > 0) then
        if (is_unknown(from)) return
      end if
    end if
    count = 0
    is_known = .true.
    has_variable = variable_at(to) > 0
    if (has_variable) is_known = have_parts(to, bytes)
    if (from > 0) then
      if (variable_at(from) > 0) then
        has_variable = .true.
        if (is_known) is_known = have_parts(from, bytes)
      end if
    end if
    if (count == 0 .or. .not. is_known) then
      if (.not. is_last) return
      count = 0
      if (whole_type(bytes) /= t_none) then          ! one number is no block
        count = 1
        place(1) = 0
        type(1) = whole_type(bytes)
      end if
      if (count == 0 .and. .not. (is_known .and. has_variable)) return
    end if
    answer = are_filled(bytes)
  end function can_split

  function have_parts(address, bytes) result(answer) ! adds those of a variable. Not if some of them overlap
    integer, intent(in) :: address
    integer(int64), intent(in) :: bytes
    logical :: answer
    integer :: k, p, i, at
    integer(int64) :: first, behind
    answer = .false.
    k = variable_at(address)
    p = first_part(k)
    do while (p > 0)
      first = part_place(p) - (n_of(address) - variable_offset(k))
      behind = first + type_bytes(part_type(p))
      if (behind > 0 .and. first < bytes) then
        if (first < 0 .or. behind > bytes) return
        at = 1
        do i = 1, count
          if (place(i) + type_bytes(type(i)) <= first) at = i + 1
        end do
        if (at <= count) then
          if (place(at) == first .and. type_bytes(type(at)) == type_bytes(part_type(p))) then
            p = next_part(p)
            cycle
          end if
          if (place(at) < behind) return
        end if
        if (count == most_parts) return
        do i = count, at, -1
          place(i + 1) = place(i)
          type(i + 1) = type(i)
        end do
        count = count + 1
        place(at) = first
        type(at) = part_type(p)
      end if
      p = next_part(p)
    end do
    answer = .true.
  end function have_parts

  function are_filled(bytes) result(answer)          ! what no part has is copied as well, in the largest numbers that fit
    integer(int64), intent(in) :: bytes
    logical :: answer
    integer(int64) :: at, behind
    integer :: i, k, filler
    answer = .false.
    at = 0
    i = 1
    do while (at < bytes)
      behind = bytes
      if (i <= count) behind = place(i)
      if (behind > at) then
        filler = t_u8
        if (behind - at >= 2 .and. iand(at, 1_int64) == 0) filler = t_u16
        if (behind - at >= 4 .and. iand(at, 3_int64) == 0) filler = t_u32
        if (behind - at >= 8 .and. iand(at, 7_int64) == 0) filler = t_u64
        if (count == most_parts) return
        do k = count, i, -1
          place(k + 1) = place(k)
          type(k + 1) = type(k)
        end do
        count = count + 1
        place(i) = at
        type(i) = filler
      end if
      at = place(i) + type_bytes(type(i))
      i = i + 1
    end do
    answer = .true.
  end function are_filled

  subroutine split_copy(v)                              ! all loads come first, as source and target can overlap
    integer, intent(in) :: v
    integer :: i, w, to, from, loaded(most_parts)
    to = final_value(x_of(v))
    from = 0
    if (code_of(v) == o_copy_memory) from = final_value(y_of(v))
    do i = 1, count
      if (from > 0) then
        w = make_value(o_load, type(i), from, 0, place(i))
        fact_of(w) = a_of(v)
        call note_part(from, place(i), type(i))
      else
        w = make_value(o_constant, type(i), 0, 0, 0_int64)
      end if
      call link_before(w, v)
      loaded(i) = w
    end do
    do i = 1, count
      w = make_value(o_store, type(i), to, loaded(i), place(i))
      fact_of(w) = fact_of(v)
      call link_before(w, v)
      call note_part(to, place(i), type(i))
    end do
    call unlink(v)
  end subroutine split_copy

end module copies
