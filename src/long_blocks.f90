! Long blocks without branches, as of a generated formula, have more real numbers alive than registers, and no register keeps one
! while a procedure is called. A number that is needed soon and again much later becomes two: the first lives for a short time and
! finds a register, the second waits in memory. Otherwise even the next operation would wait for memory.
module long_blocks
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, o_call, o_call_address, o_constant
  use values, only: values_count, code_of, type_of, a_of, lanes_of, block_of, first_of, next_of, end_value, &
                    grow, make_value, link_before, link_last, c_bits, c_phi, c_wide_call
  use operands, only: list_operands, listed, listed_count, places_in, operand_at, put_operand
  use edges, only: sequence, reached_count
  use processor, only: is_arm64
  implicit none
  private
  public :: split_in_long_blocks

  integer, parameter :: shortest = 12                ! operations
  integer, allocatable :: outside(:)                 ! 1: other blocks need the value, too
  integer, allocatable :: member(:)                  ! operations of the block
  integer :: members
  integer, allocatable :: crowded(:)                 ! so many of the first operations stand where registers are missing
  integer, allocatable :: first_use(:), last_use(:)  ! of each value in the block
  integer, allocatable :: use_at(:), use_place(:), next_use(:)
  integer :: uses

contains

  subroutine split_in_long_blocks()
    integer :: i, b, v, last
    last = values_count
    if (.not. has_long_block()) return
    call find_outside()
    call grow(first_use, last + 1)
    call grow(last_use, last + 1)
    do v = 1, last
      first_use(v) = 0
      last_use(v) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      call list_members(b)
      if (members < shortest) cycle
      call list_uses(b)
      if (is_crowded(b)) then
        do v = 1, members
          call split_value((member(v)), v, b)
        end do
      end if
      call forget_uses()
    end do
  end subroutine split_in_long_blocks

  function has_long_block() result(answer)
    logical :: answer
    integer :: i
    answer = .true.
    do i = 1, reached_count
      call list_members((sequence(i)))
      if (members >= shortest) return
    end do
    answer = .false.
  end function has_long_block

  subroutine list_members(b)
    integer, intent(in) :: b
    integer :: v
    members = 0
    v = first_of(b)
    do while (v > 0)
      if (code_of(v) /= c_phi) then
        members = members + 1
        call grow(member, members)
        member(members) = v
      end if
      v = next_of(v)
    end do
  end subroutine list_members

  subroutine find_outside()
    integer :: i, k, b, v
    call grow(outside, values_count + 1)
    do v = 1, values_count
      outside(v) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      if (end_value(b) > 0) outside(end_value(b)) = 1
      v = first_of(b)
      do while (v > 0)
        call list_operands(v)
        do k = 1, listed_count
          if (code_of(v) == c_phi .or. block_of(listed(k)) /= b) outside(listed(k)) = 1
        end do
        v = next_of(v)
      end do
    end do
  end subroutine find_outside

  subroutine list_uses(b)                            ! from the last one on, so that each list begins with the first
    integer, intent(in) :: b
    integer :: i, k, v, x
    uses = 0
    do i = members, 1, -1
      v = member(i)
      do k = 1, places_in(v)
        x = operand_at(v, k)
        if (x == 0) cycle
        uses = uses + 1
        call grow(use_at, uses)
        call grow(use_place, uses)
        call grow(next_use, uses)
        use_at(uses) = i
        use_place(uses) = k
        next_use(uses) = first_use(x)
        first_use(x) = uses
        if (last_use(x) == 0) last_use(x) = i
      end do
    end do
    if (end_value(b) > 0) last_use(end_value(b)) = members
  end subroutine list_uses

  subroutine forget_uses()
    integer :: i, k, v, x
    do i = 1, members
      v = member(i)
      do k = 1, places_in(v)
        x = operand_at(v, k)
        if (x > 0 .and. x <= size(first_use)) then
          first_use(x) = 0
          last_use(x) = 0
        end if
      end do
    end do
  end subroutine forget_uses

  ! Counts the real numbers alive at each operation, those that only pass through the block not
  function is_crowded(b) result(answer)
    integer, intent(in) :: b
    logical :: answer
    integer :: i, k, v, x, alive, most
    most = 13                                        ! of 16, as two are for the work of single operations
    if (is_arm64) most = 24
    call grow(crowded, members + 1)
    do i = 1, members + 1
      crowded(i) = 0
    end do
    do i = 1, members                                ! what begins, and what ends in front of the next operation
      v = member(i)
      if (is_number(v)) then
        crowded(i) = crowded(i) + 1
        k = max(last_use(v), i)
        if (outside(v) == 1) k = members
        crowded(k + 1) = crowded(k + 1) - 1
      end if
      do k = 1, places_in(v)
        x = operand_at(v, k)
        if (x == 0) cycle
        if (block_of(x) == b .and. code_of(x) /= c_phi .or. .not. is_number(x)) cycle
        if (use_at(first_use(x)) /= i .or. use_place(first_use(x)) /= k) cycle
        crowded(1) = crowded(1) + 1
        if (outside(x) == 0) crowded(last_use(x) + 1) = crowded(last_use(x) + 1) - 1
      end do
    end do
    alive = 0
    do i = 1, members
      alive = alive + crowded(i)
      crowded(i) = 0
      if (i > 1) crowded(i) = crowded(i - 1)
      if (alive > most .or. is_loud((code_of(member(i))))) crowded(i) = crowded(i) + 1
    end do
    answer = crowded(members) > 0
  end function is_crowded

  function is_loud(code) result(answer)              ! no register for a real number survives it
    integer, intent(in) :: code
    logical :: answer
    answer = code == o_call .or. code == o_call_address .or. code == c_wide_call
  end function is_loud

  function is_number(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = type_is_real(type_of(v)) .and. code_of(v) /= o_constant
  end function is_number

  subroutine split_value(v, at, b)                         ! at: its place in the block
    integer, intent(in) :: v, at, b
    integer :: u, last, far, near, next
    logical :: is_cut, is_given                      ! is_given: the last use is a call
    if (outside(v) == 1 .or. .not. is_number(v) .or. lanes_of(v) > 0) return
    if (first_use(v) == 0) return
    last = at
    far = 0
    near = v
    u = first_use(v)
    do while (u > 0)
      is_cut = crowded(use_at(u) - 1) > crowded(last)          ! registers are missing since the last use
      is_given = last > at .and. use_at(u) > last .and. is_loud((code_of(member(last))))
      if (is_cut .or. is_given) then
        if (far == 0) then
          far = v
          if (last > at) then
            far = new_copy(v)
            if (is_given) call link_before(far, (member(last)))
            if (.not. is_given) call put_behind(far, (member(last)), b)
          end if
        end if
        near = far
        next = next_use(u)
        do while (next > 0)
          if (use_at(next) /= use_at(u)) exit
          next = next_use(next)
        end do
        if (next > 0) then                           ! a register for two uses next to each other
          if (crowded(use_at(next) - 1) == crowded(use_at(u))) then
            near = new_copy(far)
            call link_before(near, (member(use_at(u))))
          end if
        end if
      end if
      last = use_at(u)
      if (near /= v) call put_operand((member(last)), (use_place(u)), near)
      u = next_use(u)
    end do
  end subroutine split_value

  function new_copy(v) result(w)
    integer, intent(in) :: v
    integer :: w
    w = make_value(c_bits, (type_of(v)), v, 0, 0_int64)
    a_of(w) = type_of(v)
  end function new_copy

  subroutine put_behind(w, v, b)
    integer, intent(in) :: w, v, b
    if (next_of(v) > 0) call link_before(w, (next_of(v)))
    if (next_of(v) == 0) call link_last(b, w)
  end subroutine put_behind

end module long_blocks
