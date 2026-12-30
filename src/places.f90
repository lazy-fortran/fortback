! A variable whose address a procedure knows, or that belongs to its caller, stands in memory. In a loop that loads and stores it
! alone it becomes a value all the same: it is loaded in front and stored on each way out. For this the loop gets a variable of
! its own, which promotion replaces.
module places
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, t_u64, o_call, o_load, o_store, o_local, o_parameter
  use values, only: block_count, block_of, code_of, type_of, x_of, n_of, a_of, next_of, first_of, end_kind, to_1, &
                    order, order_count, variables, add_variable, frame_bytes, returns_twice, new_block, make_value, link_last, &
                    final_value, has_effect, is_constant, grow, fact_of, fact_scope, fact_outside, s_own, e_jump
  use memory, only: is_named, are_apart, is_private
  use edges, only: sequence, reached_count, loop_head, loop_before, successor, successors, set_successor, add_from, dominates, &
                   shorten_phis, find_blocks_before, find_dominators
  use loops, only: front_of, is_in_loop, is_outside
  implicit none
  private
  public :: keep_in_loops

  integer, parameter :: most = 200, most_exits = 6, most_kept = 12
  integer, allocatable :: loud(:), blocks_in(:)      ! for the first block of a loop: 1 calls, 2 other effects. Number of blocks
  integer :: count, access(most)                     ! the loads and stores of the loop
  integer :: exits, exit_from(most_exits), exit_way(most_exits), exit_block(most_exits)
  integer :: old_variables, old_blocks
  !$omp threadprivate(loud, blocks_in, count, access, exits, exit_from, exit_way, exit_block, old_variables, old_blocks)

contains

  subroutine keep_in_loops(is_changed)               ! fronts of loops are known
    logical, intent(out) :: is_changed
    integer :: i, h, total
    is_changed = .false.
    if (returns_twice) return
    call find_quiet_loops()
    old_variables = variables
    old_blocks = block_count
    total = reached_count
    do i = 1, total
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (loud(h) == 2 .or. front_of(h) == 0) cycle
      call look_at(h, i, total, is_changed)
    end do
    if (.not. is_changed) return
    call find_blocks_before()
    call shorten_phis()
    call find_dominators()
  end subroutine keep_in_loops

  subroutine find_quiet_loops()
    integer :: i, b, v, h, is_loud, code
    call grow(loud, block_count)
    call grow(blocks_in, block_count)
    do i = 1, block_count
      loud(i) = 0
      blocks_in(i) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      if (loop_head(b) == 0) cycle
      is_loud = 0
      v = first_of(b)
      do while (v > 0 .and. is_loud < 2)
        code = code_of(v)
        if (has_effect(code) .and. code /= o_store) then
          if (code /= o_call) is_loud = 2
          if (code == o_call .and. n_of(v) == 0) is_loud = max(is_loud, 1)
        end if
        v = next_of(v)
      end do
      h = loop_head(b)
      do while (h > 0)
        loud(h) = max(loud(h), is_loud)
        blocks_in(h) = blocks_in(h) + 1
        h = loop_before(h)
      end do
    end do
  end subroutine find_quiet_loops

  subroutine look_at(h, at, total, is_changed)       ! h is number at in the sequence
    integer, intent(in) :: h, at, total
    logical, intent(inout) :: is_changed
    integer :: i, b, v, k, found, kept, s
    count = 0
    exits = 0
    found = 0
    do i = at, total
      b = sequence(i)
      if (.not. is_in_loop(b, h)) cycle
      found = found + 1
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == o_load .or. code_of(v) == o_store) then
          if (count == most) return
          count = count + 1
          access(count) = v
        end if
        v = next_of(v)
      end do
      do k = 1, successors(b)
        s = successor(b, k)
        if (s <= old_blocks) then
          if (is_in_loop(s, h)) cycle
        end if
        if (exits == most_exits) return
        exits = exits + 1
        exit_from(exits) = b
        exit_way(exits) = k
        exit_block(exits) = 0
      end do
      if (found == blocks_in(h)) exit
    end do
    kept = 0
    do i = 1, count
      if (access(i) == 0) cycle
      if (code_of(access(i)) /= o_store) cycle
      if (loud(h) == 1 .and. .not. is_private(access(i))) cycle
      if (.not. is_alone(i, h)) cycle
      call keep((access(i)), h)
      is_changed = .true.
      kept = kept + 1
      if (kept == most_kept) return
    end do
  end subroutine look_at

  function is_alone(i, h) result(answer)             ! no other access can meet the place of store i
    integer, intent(in) :: i, h
    logical :: answer, is_always
    integer :: s, m, k, x
    answer = .false.
    s = access(i)
    x = final_value(x_of(s))
    if (.not. is_named(x)) then
      if (is_constant(x) .or. .not. is_outside(x, h)) return
    else if (code_of(x) == o_local .and. a_of(x) > old_variables) then
      return
    end if
    is_always = .false.
    do k = 1, count
      m = access(k)
      if (m == 0 .or. m == s) cycle
      if (is_same_place(s, m)) cycle
      if (.not. are_apart(s, m, front_of(h))) return
    end do
    answer = .true.
    if (code_of(x) == o_local) return
    ! Another thread can see this memory and it may not be there, so it is stored only if the loop does it in any case
    do k = 1, count
      m = access(k)
      if (m == 0) cycle
      if (code_of(m) /= o_store) cycle
      if (is_same_place(s, m)) then
        if (is_on_each_way(m)) is_always = .true.
      end if
    end do
    answer = is_always
  end function is_alone

  function is_on_each_way(m) result(answer)
    integer, intent(in) :: m
    logical :: answer
    integer :: k
    answer = .false.
    do k = 1, exits
      if (.not. dominates(block_of(m), exit_from(k))) return
    end do
    answer = .true.
  end function is_on_each_way

  function is_same_place(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    integer :: x, y
    x = final_value(x_of(a))
    y = final_value(x_of(b))
    answer = x == y .and. n_of(a) == n_of(b) .and. type_bytes(type_of(a)) == type_bytes(type_of(b))
    if (answer) return
    answer = is_named(x) .and. code_of(x) == code_of(y) .and. a_of(x) == a_of(y) .and. &
             n_of(x) + n_of(a) == n_of(y) + n_of(b) .and. type_bytes(type_of(a)) == type_bytes(type_of(b))
  end function is_same_place

  subroutine keep(s, h)                              ! the place of store s
    integer, intent(in) :: s, h
    integer :: x, inside, k, w, type, fact, f
    integer(int64) :: at
    x = final_value(x_of(s))
    at = n_of(s)
    type = type_of(s)
    fact = fact_of(s)
    do while (fact > 0)                              ! what holds only in a part of the procedure is left out
      if (fact_scope(fact) <= s_own) exit
      fact = fact_outside(fact)
    end do
    f = front_of(h)
    call add_variable(frame_bytes, 8_int64)
    inside = make_value(o_local, t_u64, 0, 0, frame_bytes)
    a_of(inside) = variables
    frame_bytes = frame_bytes + 8
    w = loaded(f, address_like(f, x), type, at, fact)
    call link_last(f, inside)
    call store(f, inside, w, type, 0_int64, 0)
    do k = count, 1, -1                              ! access(k) is s itself for one k
      if (access(k) == 0 .or. access(k) == s) cycle
      if (.not. is_same_place(s, (access(k)))) cycle
      x_of(access(k)) = inside
      n_of(access(k)) = 0
      access(k) = 0
    end do
    do k = 1, exits
      if (exit_block(k) == 0) call open_exit(k)
      f = exit_block(k)
      w = loaded(f, inside, type, 0_int64, 0)
      call store(f, address_like(f, x), w, type, at, fact)
    end do
    do k = 1, count
      if (access(k) == s) access(k) = 0
    end do
    x_of(s) = inside
    n_of(s) = 0
  end subroutine keep

  function address_like(b, x) result(w)
    integer, intent(in) :: b, x
    integer :: w
    w = x
    if (.not. is_named(x) .and. code_of(x) /= o_parameter) return
    w = make_value((code_of(x)), t_u64, 0, 0, (n_of(x)))
    a_of(w) = a_of(x)
    call link_last(b, w)
  end function address_like

  function loaded(b, x, type, at, fact) result(w)
    integer, intent(in) :: b, x, type, fact
    integer(int64), intent(in) :: at
    integer :: w
    w = make_value(o_load, type, x, 0, at)
    fact_of(w) = fact
    call link_last(b, w)
  end function loaded

  subroutine store(b, x, y, type, at, fact)
    integer, intent(in) :: b, x, y, type, fact
    integer(int64), intent(in) :: at
    integer :: w
    w = make_value(o_store, type, x, y, at)
    fact_of(w) = fact
    call link_last(b, w)
  end subroutine store

  subroutine open_exit(k)                            ! a block on this way out, in front of where it leads
    integer, intent(in) :: k
    integer :: new, s, i, place
    s = successor(exit_from(k), exit_way(k))
    new = new_block()
    exit_block(k) = new
    end_kind(new) = e_jump
    to_1(new) = s
    call add_from(s, (exit_from(k)), new)
    call set_successor((exit_from(k)), (exit_way(k)), new)
    place = 0
    do i = 1, order_count
      if (order(i) == s) place = i
    end do
    order_count = order_count + 1
    call grow(order, order_count)
    do i = order_count, place + 1, -1
      order(i) = order(i - 1)
    end do
    order(place) = new
  end subroutine open_exit

end module places
