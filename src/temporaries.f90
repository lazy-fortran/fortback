! Memory for values that live until a statement ends is a variable of the procedure, if its size is known and small. Where nothing
! else is taken, the mark and the release go away.
module temporaries
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: t_u64, o_call, o_local
  use values, only: values_count, code_of, x_of, y_of, n_of, a_of, block_of, next_of, operand, first_of, variables, frame_bytes, &
                    make_value, link_before, unlink, add_variable, is_constant, grow, returns_twice, m_mark, m_complete_mark, &
                    m_take, m_release, m_pure, replace
  use operands, only: resolve_all
  use edges, only: sequence, reached_count, dominates, loop_head, find_loops
  implicit none
  private
  public :: place_temporaries

  integer(int64), parameter :: largest = 1024, largest_frame = 16384
  integer, allocatable :: calls(:)                   ! those with n > 0, in the order of their blocks
  integer, allocatable :: position(:)                ! of a call in this list
  integer, allocatable :: release_of(:), next_release(:)       ! for the call of a mark: where its releases stand in the list
  integer :: count

contains

  subroutine place_temporaries(is_changed)
    logical, intent(out) :: is_changed
    integer :: i, k, v
    logical :: is_needed
    is_changed = .false.
    if (returns_twice) return
    call find_calls()
    if (count == 0) return
    call find_loops()
    do i = 1, count
      v = calls(i)
      if (n_of(v) /= m_take) cycle
      if (.not. is_constant(operand(x_of(v)))) cycle
      if (n_of(operand(x_of(v))) > largest .or. frame_bytes > largest_frame) cycle
      if (.not. ends_in_loop(v)) cycle
      call place(v)
      is_changed = .true.
    end do
    do i = 1, count
      v = calls(i)
      if (n_of(v) /= m_complete_mark .or. block_of(v) == 0) cycle
      is_needed = .false.
      do k = 1, count
        if (n_of(calls(k)) /= m_take .or. block_of(calls(k)) == 0) cycle
        if (is_within((calls(k)), v)) is_needed = .true.
      end do
      if (is_needed) cycle
      call remove(v)
      is_changed = .true.
    end do
  end subroutine place_temporaries

  subroutine find_calls()
    integer :: i, v, at, mark
    count = 0
    call resolve_all()
    call grow(position, values_count + 1)
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == o_call .and. n_of(v) > 0 .and. n_of(v) /= m_pure) then
          count = count + 1
          call grow(calls, count)
          position(v) = count
          calls(count) = v
        end if
        v = next_of(v)
      end do
    end do
    call grow(release_of, count)
    call grow(next_release, count)
    do i = 1, count
      release_of(i) = 0
    end do
    do i = 1, count
      v = calls(i)
      if (n_of(v) /= m_release) cycle
      mark = operand(x_of(v))
      if (code_of(mark) /= o_call .or. n_of(mark) <= 0 .or. n_of(mark) == m_pure) cycle
      at = position(mark)
      next_release(i) = release_of(at)
      release_of(at) = i
    end do
  end subroutine find_calls

  function is_behind(v, w) result(answer)            ! whenever v is reached, w was before
    integer, intent(in) :: v, w
    logical :: answer
    if (block_of(v) == block_of(w)) then
      answer = position(w) < position(v)
    else
      answer = dominates(block_of(w), block_of(v))
    end if
  end function is_behind

  function is_within(v, mark) result(answer)         ! no release for this mark has come before v
    integer, intent(in) :: v, mark
    logical :: answer
    integer :: i
    answer = .false.
    if (.not. is_behind(v, mark)) return
    i = release_of(position(mark))
    do while (i > 0)
      if (block_of(calls(i)) > 0) then
        if (is_behind(v, (calls(i)))) return
      end if
      i = next_release(i)
    end do
    answer = .true.
  end function is_within

  ! The memory is needed once at a time: v stands in no loop, or its mark stands in the same one
  function ends_in_loop(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: i, mark
    answer = loop_head(block_of(v)) == 0
    if (answer) return
    do i = 1, count
      mark = calls(i)
      if (n_of(mark) /= m_mark .and. n_of(mark) /= m_complete_mark) cycle
      if (block_of(mark) == 0) cycle
      if (loop_head(block_of(mark)) /= loop_head(block_of(v))) cycle
      if (.not. has_release(mark)) cycle
      if (is_within(v, mark)) answer = .true.
    end do
  end function ends_in_loop

  function has_release(mark) result(answer)
    integer, intent(in) :: mark
    logical :: answer
    integer :: i
    answer = .false.
    i = release_of(position(mark))
    do while (i > 0)
      if (block_of(calls(i)) > 0) answer = .true.
      i = next_release(i)
    end do
  end function has_release

  subroutine place(v)
    integer, intent(in) :: v
    integer(int64) :: offset, bytes
    integer :: w
    bytes = iand(max(n_of(operand(x_of(v))), 1_int64) + 7, -8_int64)
    offset = iand(frame_bytes + 15, -16_int64)
    frame_bytes = offset + bytes
    call add_variable(offset, bytes)
    w = make_value(o_local, t_u64, 0, 0, offset)
    a_of(w) = variables
    call link_before(w, v)
    call replace(v, w)
  end subroutine place

  subroutine remove(mark)                            ! and what releases its memory
    integer, intent(in) :: mark
    integer :: i, v
    if (.not. has_release(mark)) return
    i = release_of(position(mark))
    do while (i > 0)
      v = calls(i)
      if (block_of(v) > 0) call unlink(v)
      i = next_release(i)
    end do
    y_of(mark) = 0
    call unlink(mark)
  end subroutine remove

end module temporaries
