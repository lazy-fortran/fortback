! A slow operation behind a join that one of the ways to it has already done: the other ways do it as well, and a phi takes the result.
! No way does more than before. In front of a loop this also serves what a round needs from the round before.
module joins
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, o_call, o_divide, o_square_root
  use values, only: code_of, type_of, x_of, y_of, z_of, a_of, n_of, lanes_of, block_of, first_of, next_of, same_as, operand, &
                    operand_from, end_kind, final_value, resolve, make_value, new_operands, link_first, link_last, unlink, m_pure, &
                    c_phi, e_jump
  use edges, only: sequence, reached_count, before_first, before_count, before, dominates
  implicit none
  private
  public :: join_ways

  integer, parameter :: most = 200, most_ways = 8
  integer :: found, slow(most)
  !$omp threadprivate(found, slow)

contains

  subroutine join_ways(is_changed)                   ! dominators are known
    logical, intent(out) :: is_changed
    integer :: i, v, ways
    is_changed = .false.
    found = 0
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (is_slow(v) .and. found < most) then
          call resolve(v)
          found = found + 1
          slow(found) = v
        end if
        v = next_of(v)
      end do
    end do
    do i = 1, found
      ways = before_count(block_of(slow(i)))
      if (ways >= 2 .and. ways <= most_ways) call join((slow(i)), is_changed)
    end do
  end subroutine join_ways

  function is_slow(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (lanes_of(v) /= 0 .or. .not. type_is_real(type_of(v))) return
    if (code_of(v) == o_call) answer = n_of(v) == m_pure
    if (code_of(v) == o_divide .or. code_of(v) == o_square_root) answer = .true.
  end function is_slow

  subroutine join(v, is_changed)
    integer, intent(in) :: v
    logical, intent(inout) :: is_changed
    integer :: known(most_ways), b, i, k, p, w, first
    logical :: is_any
    b = block_of(v)
    is_any = .false.
    do i = 1, before_count(b)
      p = before(before_first(b) + i - 1)
      known(i) = 0
      do k = 1, found
        w = slow(k)
        if (block_of(w) == 0) cycle
        if (.not. is_same(v, w, b, p)) cycle
        if (dominates((block_of(w)), p)) known(i) = w
        if (known(i) > 0) exit
      end do
      if (known(i) > 0) is_any = .true.
      if (known(i) == 0 .and. (end_kind(p) /= e_jump .or. .not. has_operands(v, b, p))) return
    end do
    if (.not. is_any) return
    first = new_operands(before_count(b))
    do i = 1, before_count(b)
      p = before(before_first(b) + i - 1)
      w = known(i)
      if (w == 0) w = copy_of(v, b, p)
      operand(first + i - 1) = w
      operand_from(first + i - 1) = p
    end do
    w = make_value(c_phi, (type_of(v)), first, (before_count(b)), 0_int64)
    call link_first(b, w)
    same_as(v) = w
    call unlink(v)
    is_changed = .true.
  end subroutine join

  function on_way(x, b, p) result(w)                 ! what x of block b is at the end of p, 0: not known there
    integer, intent(in) :: x, b, p
    integer :: w, k
    w = final_value(x)
    if (w == 0) return
    if (block_of(w) /= b) return                     ! it stands in front of all ways
    k = w
    w = 0
    if (code_of(k) == c_phi) w = way_of(k, p)
  end function on_way

  function way_of(v, p) result(w)
    integer, intent(in) :: v, p
    integer :: w, k
    w = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (operand_from(k) == p) w = final_value(operand(k))
    end do
  end function way_of

  function has_operands(v, b, p) result(answer)
    integer, intent(in) :: v, b, p
    logical :: answer
    integer :: k
    answer = .true.
    if (code_of(v) == o_call) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (on_way((operand(k)), b, p) == 0) answer = .false.
      end do
      return
    end if
    answer = on_way((x_of(v)), b, p) > 0
    if (answer .and. y_of(v) > 0) answer = on_way((y_of(v)), b, p) > 0
  end function has_operands

  function is_same(v, w, b, p) result(answer)        ! w is what v would be at the end of p
    integer, intent(in) :: v, w, b, p
    logical :: answer
    integer :: k
    answer = code_of(v) == code_of(w) .and. type_of(v) == type_of(w) .and. a_of(v) == a_of(w) .and. n_of(v) == n_of(w) .and. &
             z_of(v) == z_of(w)
    if (.not. answer) return
    if (code_of(v) == o_call) then
      answer = y_of(v) == y_of(w)
      if (.not. answer) return
      do k = 0, y_of(v) - 1
        if (on_way((operand(x_of(v) + k)), b, p) /= final_value(operand(x_of(w) + k))) answer = .false.
      end do
      return
    end if
    answer = on_way((x_of(v)), b, p) == final_value(x_of(w))
    if (answer .and. y_of(v) > 0) answer = on_way((y_of(v)), b, p) == final_value(y_of(w))
  end function is_same

  function copy_of(v, b, p) result(w)
    integer, intent(in) :: v, b, p
    integer :: w, first, k, x, y
    if (code_of(v) == o_call) then
      first = new_operands(y_of(v))
      do k = 0, y_of(v) - 1
        x = on_way((operand(x_of(v) + k)), b, p)
        operand(first + k) = x
        operand_from(first + k) = 0
      end do
      w = make_value(o_call, (type_of(v)), first, (y_of(v)), (n_of(v)))
    else
      x = on_way((x_of(v)), b, p)
      y = 0
      if (y_of(v) > 0) y = on_way((y_of(v)), b, p)
      w = make_value((code_of(v)), (type_of(v)), x, y, (n_of(v)))
    end if
    a_of(w) = a_of(v)
    call link_last(p, w)
  end function copy_of

end module joins
