! What follows from the edges between the blocks: which blocks are reached, the blocks before each one, dominators and loops.
module edges
  use values, only: code_of, x_of, y_of, block_of, next_of, before_of, operand, operand_from, block_count, first_of, last_of, &
                    end_kind, end_value, end_type, to_1, to_2, case_first, case_count, case_to, order, order_count, is_reached, &
                    joined_to, new_block, new_operands, grow, c_phi, e_jump, e_branch, e_switch, replace
  implicit none
  private
  public :: is_open, is_entered
  public :: comes_before, rename_before, add_from, add_edge, add_operand, set_successor, shorten_phis
  public :: replace_successor, tidy_blocks, find_blocks_before, find_dominators, find_loops, split_edges, dominates, &
            keep_loops_together, &
            successors, successor
  public :: before_first, before_count, before, sequence, walk, reached_count, above, loop_head, loop_depth, position, loop_before

  integer, allocatable :: before_first(:), before_count(:), before(:)  ! blocks from which one comes to b, each once
  integer, allocatable :: sequence(:)                ! reached blocks, each behind those that dominate it
  integer, allocatable :: position(:)                ! place of a block there
  integer :: reached_count
  integer :: before_total                            ! elements of before in use
  integer, allocatable :: above(:)                   ! the nearest dominator, 0 for the first block
  integer, allocatable :: enter(:), leave(:)         ! of a walk through the tree of dominators
  integer, allocatable :: walk(:)                    ! reached blocks in this order, each also behind all from which one comes to it,
                                                     ! except along loops. What a block dominates follows it at once
  integer, allocatable :: loop_head(:)               ! first block of the innermost loop around b, 0: none
  integer, allocatable :: loop_before(:)             ! for the first block of a loop: head of the loop around it
  integer, allocatable :: loop_depth(:)
  integer, allocatable :: waiting(:), step(:), child(:), sister(:), mark(:), more(:), behind(:)

contains

  function successors(b) result(count)
    integer, intent(in) :: b
    integer :: count
    count = 0
    if (end_kind(b) == e_jump) count = 1
    if (end_kind(b) == e_branch) count = 2
    if (end_kind(b) == e_switch) count = 1 + case_count(b)
  end function successors

  function successor(b, k) result(s)
    integer, intent(in) :: b, k
    integer :: s
    if (k == 1) then
      s = to_1(b)
    else if (end_kind(b) == e_branch) then
      s = to_2(b)
    else
      s = case_to(case_first(b) + k - 2)
    end if
  end function successor

  subroutine set_successor(b, k, s)
    integer, intent(in) :: b, k, s
    if (k == 1) then
      to_1(b) = s
    else if (end_kind(b) == e_branch) then
      to_2(b) = s
    else
      case_to(case_first(b) + k - 2) = s
    end if
  end subroutine set_successor

  subroutine replace_successor(b, old, new)
    integer, intent(in) :: b, old, new
    integer :: k
    do k = 1, successors(b)
      if (successor(b, k) == old) call set_successor(b, k, new)
    end do
  end subroutine replace_successor

  subroutine room_for_blocks()
    integer :: i
    call grow(before_first, block_count + 1)
    call grow(before_count, block_count + 1)
    call grow(sequence, block_count + 1)
    call grow(position, block_count + 1)
    call grow(above, block_count + 1)
    call grow(enter, block_count + 1)
    call grow(leave, block_count + 1)
    call grow(walk, block_count + 1)
    call grow(loop_head, block_count + 1)
    call grow(loop_before, block_count + 1)
    call grow(loop_depth, block_count + 1)
    call grow(waiting, block_count + 1)
    call grow(step, block_count + 1)
    call grow(child, block_count + 1)
    call grow(sister, block_count + 1)
    call grow(mark, block_count + 1)
    if (allocated(is_reached)) then
      if (size(is_reached) < block_count) deallocate (is_reached)
    end if
    if (.not. allocated(is_reached)) allocate (is_reached(2*block_count + 100))
    do i = 1, block_count
      is_reached(i) = .false.
    end do
  end subroutine room_for_blocks

  ! ------ Reached blocks

  subroutine find_reached()                          ! and their sequence: each behind all before it, except along loops
    integer :: b, s, count, i, k
    call room_for_blocks()
    count = 1
    waiting(1) = order(1)
    step(1) = 0
    is_reached(order(1)) = .true.
    reached_count = 0
    do while (count > 0)
      b = waiting(count)
      if (step(count) < successors(b)) then
        step(count) = step(count) + 1
        s = successor(b, step(count))
        if (.not. is_reached(s)) then
          is_reached(s) = .true.
          count = count + 1
          waiting(count) = s
          step(count) = 0
        end if
      else
        reached_count = reached_count + 1
        sequence(reached_count) = b
        count = count - 1
      end if
    end do
    do i = 1, reached_count/2
      k = sequence(i)
      sequence(i) = sequence(reached_count + 1 - i)
      sequence(reached_count + 1 - i) = k
    end do
    do i = 1, reached_count
      position(sequence(i)) = i
    end do
  end subroutine find_reached

  subroutine find_blocks_before()
    integer :: i, k, b, s, total
    call find_reached()
    do i = 1, block_count
      before_count(i) = 0
      mark(i) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      do k = 1, successors(b)
        s = successor(b, k)
        if (mark(s) == b) cycle
        mark(s) = b
        before_count(s) = before_count(s) + 1
      end do
    end do
    total = 0
    do i = 1, block_count
      before_first(i) = total + 1
      total = total + before_count(i)
      before_count(i) = 0
      mark(i) = 0
    end do
    call grow(before, total + 1)
    before_total = total
    do i = 1, reached_count
      b = sequence(i)
      do k = 1, successors(b)
        s = successor(b, k)
        if (mark(s) == b) cycle
        mark(s) = b
        before(before_first(s) + before_count(s)) = b
        before_count(s) = before_count(s) + 1
      end do
    end do
  end subroutine find_blocks_before

  function comes_before(p, b) result(answer)         ! there is an edge from p to b
    integer, intent(in) :: p, b
    logical :: answer
    integer :: k
    answer = .false.
    if (.not. is_reached(p)) return
    do k = 1, before_count(b)
      if (before(before_first(b) + k - 1) == p) then
        answer = .true.
        return
      end if
    end do
  end function comes_before

  ! ------ Fewer blocks

  ! Blocks that are not reached and empty ones go, two blocks with one edge between them become one
  subroutine tidy_blocks()
    integer :: i, k, b, s
    logical :: is_changed
    call find_blocks_before()
    call shorten_phis()
    is_changed = .false.
    do i = 1, reached_count
      b = sequence(i)
      do k = 1, successors(b)
        s = target_behind(successor(b, k))
        if (s /= successor(b, k)) then
          call set_successor(b, k, s)
          is_changed = .true.
        end if
      end do
      if (end_kind(b) == e_branch .and. to_1(b) == to_2(b)) then
        end_kind(b) = e_jump
        end_value(b) = 0
        is_changed = .true.
      end if
    end do
    if (is_changed) then
      call find_blocks_before()
      call shorten_phis()
    end if
    do i = 1, reached_count
      b = sequence(i)
      if (.not. is_reached(b)) cycle
      do while (end_kind(b) == e_jump)
        s = to_1(b)
        if (before_count(s) /= 1 .or. s == b .or. s == order(1)) exit
        call join(b, s)
      end do
    end do
    k = 0
    do i = 1, order_count
      if (.not. is_reached(order(i))) cycle
      k = k + 1
      order(k) = order(i)
    end do
    order_count = k
    call find_blocks_before()
  end subroutine tidy_blocks

  function target_behind(b) result(t)                ! behind empty blocks, unless a phi knows them
    integer, intent(in) :: b
    integer :: t, steps
    t = b
    do steps = 1, 20
      if (first_of(t) /= 0 .or. end_kind(t) /= e_jump) return
      if (to_1(t) == t) return
      if (first_of(to_1(t)) > 0) then
        if (code_of(first_of(to_1(t))) == c_phi) return
      end if
      t = to_1(t)
    end do
  end function target_behind

  subroutine join(b, s)                              ! s stands behind b alone
    integer, intent(in) :: b, s
    integer :: v, k, t
    v = first_of(s)
    do while (v > 0)                                 ! its phis have one operand
      if (code_of(v) /= c_phi) exit
      call replace(v, (operand(x_of(v))))
      v = first_of(s)
    end do
    v = first_of(s)
    if (v > 0) then
      if (last_of(b) > 0) then
        next_of(last_of(b)) = v
        before_of(v) = last_of(b)
      else
        first_of(b) = v
      end if
      last_of(b) = last_of(s)
      do while (v > 0)
        block_of(v) = b
        v = next_of(v)
      end do
    end if
    end_kind(b) = end_kind(s)
    end_value(b) = end_value(s)
    end_type(b) = end_type(s)
    to_1(b) = to_1(s)
    to_2(b) = to_2(s)
    case_first(b) = case_first(s)
    case_count(b) = case_count(s)
    is_reached(s) = .false.
    joined_to(s) = b
    first_of(s) = 0
    last_of(s) = 0
    do k = 1, successors(b)
      t = successor(b, k)
      call rename_before(t, s, b)
    end do
  end subroutine join

  subroutine rename_before(t, old, new)              ! t follows the block new instead of old
    integer, intent(in) :: t, old, new
    integer :: v, k
    v = first_of(t)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (operand_from(k) == old) operand_from(k) = new
      end do
      v = next_of(v)
    end do
    do k = before_first(t), before_first(t) + before_count(t) - 1
      if (before(k) == old) before(k) = new
    end do
  end subroutine rename_before

  subroutine shorten_phis()                          ! operands of blocks that do not come before any more go
    integer :: i, b, v, k, count
    do i = 1, reached_count
      b = sequence(i)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        count = 0
        do k = x_of(v), x_of(v) + y_of(v) - 1
          if (.not. comes_before(operand_from(k), b)) cycle
          operand(x_of(v) + count) = operand(k)
          operand_from(x_of(v) + count) = operand_from(k)
          count = count + 1
        end do
        y_of(v) = count
        v = next_of(v)
      end do
    end do
  end subroutine shorten_phis

  ! Values on the way from a block with several next ones to one with several before get a block of their own if phis need them
  subroutine split_edges()
    integer :: i, k, b, s, new, count, place
    count = 0
    do i = 1, reached_count
      b = sequence(i)
      if (successors(b) < 2) cycle
      do k = 1, successors(b)
        s = successor(b, k)
        if (first_of(s) == 0) cycle
        if (code_of(first_of(s)) /= c_phi) cycle
        new = new_block()
        end_kind(new) = e_jump
        to_1(new) = s
        call add_from(s, b, new)
        call set_successor(b, k, new)
        count = count + 1
        call grow(more, count)
        call grow(behind, count)
        more(count) = new
        behind(count) = b
      end do
    end do
    if (count == 0) return
    call grow(waiting, order_count + count)          ! the new blocks stand behind the one before
    place = 0
    call grow(mark, block_count)
    call grow(step, block_count)
    do i = 1, block_count
      mark(i) = 0
    end do
    do i = count, 1, -1                              ! mark: first new block behind b, linked by step
      step(more(i)) = mark(behind(i))
      mark(behind(i)) = more(i)
    end do
    do i = 1, order_count
      place = place + 1
      waiting(place) = order(i)
      k = mark(order(i))
      do while (k > 0)
        place = place + 1
        waiting(place) = k
        k = step(k)
      end do
    end do
    call grow(order, place)
    do i = 1, place
      order(i) = waiting(i)
    end do
    order_count = place
    call find_blocks_before()
    call shorten_phis()
  end subroutine split_edges

  subroutine add_from(s, old, new)                   ! the phis of s get the operand of old also from new
    integer, intent(in) :: s, old, new
    integer :: v, k, value
    v = first_of(s)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      value = 0
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (operand_from(k) == old) value = k
      end do
      call add_operand(v, (operand(value)), new)       ! a copy, because operand can move
      v = next_of(v)
    end do
  end subroutine add_from

  subroutine add_edge(p, b)                          ! before is known again after find_blocks_before
    integer, intent(in) :: p, b
    integer :: first, k
    first = before_first(b)
    call grow(before, before_total + before_count(b) + 1)
    do k = 0, before_count(b) - 1
      before(before_total + 1 + k) = before(first + k)
    end do
    before_first(b) = before_total + 1
    before_count(b) = before_count(b) + 1
    before(before_first(b) + before_count(b) - 1) = p
    before_total = before_total + before_count(b)
  end subroutine add_edge

  subroutine add_operand(v, value, from)             ! the operands move behind all others if there is no room
    integer, intent(in) :: v, value, from
    integer :: first, k
    first = new_operands(y_of(v) + 1)
    do k = 0, y_of(v) - 1
      operand(first + k) = operand(x_of(v) + k)
      operand_from(first + k) = operand_from(x_of(v) + k)
    end do
    operand(first + y_of(v)) = value
    operand_from(first + y_of(v)) = from
    x_of(v) = first
    y_of(v) = y_of(v) + 1
  end subroutine add_operand

  ! ------ Dominators, after Cooper, Harvey and Kennedy, A Simple, Fast Dominance Algorithm, 2001

  subroutine find_dominators()
    integer :: i, k, b, p, new, count
    logical :: is_changed
    do i = 1, block_count
      above(i) = 0
    end do
    b = sequence(1)
    above(b) = b
    is_changed = .true.
    do while (is_changed)
      is_changed = .false.
      do i = 2, reached_count
        b = sequence(i)
        new = 0
        do k = before_first(b), before_first(b) + before_count(b) - 1
          p = before(k)
          if (above(p) == 0) cycle
          if (new == 0) then
            new = p
          else
            new = common(p, new)
          end if
        end do
        if (above(b) /= new) then
          above(b) = new
          is_changed = .true.
        end if
      end do
    end do
    above(sequence(1)) = 0
    do i = 1, block_count
      child(i) = 0
      sister(i) = 0
    end do
    do i = reached_count, 2, -1
      b = sequence(i)
      sister(b) = child(above(b))
      child(above(b)) = b
    end do
    count = 0                                        ! a walk through the tree
    b = sequence(1)
    count = count + 1
    enter(b) = count
    walk(count) = b
    do while (b > 0)
      if (child(b) > 0) then
        k = child(b)
        child(b) = sister(k)
        b = k
        count = count + 1
        enter(b) = count
        walk(count) = b
      else
        leave(b) = count
        b = above(b)
      end if
    end do
  end subroutine find_dominators

  function common(a, b) result(c)
    integer, intent(in) :: a, b
    integer :: c, d
    c = a
    d = b
    do while (c /= d)
      do while (position(c) > position(d))
        c = above(c)
      end do
      do while (position(d) > position(c))
        d = above(d)
      end do
    end do
  end function common

  ! For a pass that follows `walk` and takes edges away: does the block b still have an edge from p? If p comes later, along a loop, it has
  function is_open(p, b) result(answer)
    integer, intent(in) :: p, b
    logical :: answer
    integer :: k
    answer = enter(p) >= enter(b)
    if (answer .or. .not. is_reached(p)) return
    answer = .true.
    do k = 1, successors(p)
      if (successor(p, k) == b) return
    end do
    answer = .false.
  end function is_open

  function is_entered(b) result(answer)              ! at all, on a way that is not that of a loop. Otherwise it counts as not reached
    integer, intent(in) :: b
    logical :: answer
    integer :: k, p
    answer = .true.
    if (b == sequence(1)) return
    do k = before_first(b), before_first(b) + before_count(b) - 1
      p = before(k)
      if (dominates(b, p)) cycle                     ! the loop comes back
      if (is_open(p, b)) return
    end do
    answer = .false.
    is_reached(b) = .false.
  end function is_entered

  function dominates(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = enter(a) <= enter(b) .and. leave(b) <= leave(a)
  end function dominates

  ! ------ Loops: the blocks from which one comes back to a block that dominates them

  subroutine find_loops()
    integer :: i, k, b, h, p, count
    do i = 1, block_count
      loop_head(i) = 0
      loop_before(i) = 0
      loop_depth(i) = 0
      mark(i) = 0
    end do
    do i = reached_count, 1, -1                      ! inner loops first
      h = sequence(i)
      count = 0
      do k = before_first(h), before_first(h) + before_count(h) - 1
        p = before(k)
        if (.not. dominates(h, p)) cycle
        if (p /= h) p = outermost(p)
        count = count + 1
        call grow(waiting, count)
        waiting(count) = p
      end do
      if (count == 0) cycle
      mark(h) = h
      do while (count > 0)
        b = waiting(count)
        count = count - 1
        if (mark(b) == h) cycle
        mark(b) = h
        if (loop_head(b) == b) then                  ! an inner loop is one block here
          loop_before(b) = h
        else
          loop_head(b) = h
        end if
        do k = before_first(b), before_first(b) + before_count(b) - 1
          p = before(k)
          if (p /= h) p = outermost(p)
          if (mark(p) == h) cycle
          count = count + 1
          call grow(waiting, count)
          waiting(count) = p
        end do
      end do
      loop_head(h) = h
    end do
    do i = 1, reached_count
      b = sequence(i)
      h = loop_head(b)
      if (h == 0) cycle
      if (h == b) then
        loop_depth(b) = 1
        if (loop_before(b) > 0) loop_depth(b) = loop_depth(loop_before(b)) + 1
      else
        loop_depth(b) = loop_depth(h)
      end if
    end do
  end subroutine find_loops

  function outermost(b) result(h)                    ! head of the largest loop found so far around b
    integer, intent(in) :: b
    integer :: h
    h = b
    if (loop_head(h) > 0) h = loop_head(h)
    do while (loop_before(h) > 0)
      h = loop_before(h)
    end do
  end function outermost

  ! Blocks of a loop stand side by side, those that leave it from its middle behind it: a round then has one jump less. For each
  ! depth, all blocks of a loop go to the place of the first one, in the same order
  subroutine keep_loops_together()
    integer :: i, b, h, depth, deepest, place, entries
    call grow(behind, block_count + 1)
    deepest = 0
    do i = 1, order_count
      deepest = max(deepest, loop_depth(order(i)))
    end do
    call grow(waiting, order_count + 1)
    do depth = 1, deepest
      do i = 1, block_count
        child(i) = 0                                 ! of the head of a loop: its first block, then linked by sister
        behind(i) = 0                                ! its last one
        sister(i) = 0
      end do
      place = 0
      do i = 1, order_count
        b = order(i)
        h = loop_at(b, depth)
        if (h == 0) then
          place = place + 1
          waiting(place) = b
        else if (child(h) == 0) then
          place = place + 1
          waiting(place) = -h
          child(h) = b
          behind(h) = b
        else
          sister(behind(h)) = b
          behind(h) = b
        end if
      end do
      entries = place
      place = 0
      do i = 1, entries
        b = waiting(i)
        if (b > 0) then
          place = place + 1
          order(place) = b
          cycle
        end if
        b = child(-b)
        do while (b > 0)
          place = place + 1
          order(place) = b
          b = sister(b)
        end do
      end do
    end do
  end subroutine keep_loops_together

  function loop_at(b, depth) result(h)               ! head of the loop with this depth around b, 0: none
    integer, intent(in) :: b, depth
    integer :: h
    h = 0
    if (loop_depth(b) < depth) return
    h = loop_head(b)
    do while (loop_depth(h) > depth)
      h = loop_before(h)
    end do
  end function loop_at

end module edges
