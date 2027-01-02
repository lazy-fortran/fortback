! What a load finds: which writing operations came before it, and which of them cannot have changed its place.
module memory
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, o_load, o_store, o_call, o_call_address, o_copy_memory, o_clear_memory, o_local, o_address, &
                o_constant, o_add, o_subtract, t_f32, t_f64
  use values, only: block_count, code_of, type_of, x_of, y_of, z_of, n_of, a_of, block_of, next_of, first_of, final_value, &
                    has_effect, is_constant, is_reached, unlink, grow, fact_of, fact_scope, fact_object, fact_outside, &
                    values_count, scope_start, lanes_of, final_block, s_own, operand, c_phi, m_take, m_pure, &
                    scale_of, has_sparing, changed, variable_is_shared, variables, end_value
  use operands, only: places_in, operand_at
  use fixed_data, only: is_fixed
  use edges, only: sequence, reached_count, above, dominates, before_first, before_count, before, is_open
  implicit none
  private
  public :: remove_overwritten, never_changes
  public :: is_call
  public :: has_stopped
  public :: open_memory, start_state, note_effect, leave_state, state, state_before, made_by, state_block, passes, are_apart, &
            is_named, are_distinct

  ! Each writing operation makes a new state of the memory. Where ways meet, a new one begins, too: made_by is -b for the block b
  integer :: states
  integer :: state                                   ! the present one
  integer, allocatable :: made_by(:), state_before(:)          ! the operation that made a state, 0: not known
  integer, allocatable :: state_block(:)
  integer, allocatable :: state_at_end(:)            ! of each block

  ! What writes between the nearest dominator of a block and the block, needed where ways meet
  integer, allocatable :: list_first(:), list_count(:)         ! count -1: too much or unknown, -2: not looked for yet
  integer, allocatable :: list(:), waiting(:), stamp(:)
  integer :: listed
  integer, parameter :: longest = 100
  integer, allocatable :: has_met(:)                 ! 1: this operation has stopped a load that comes before it
  integer :: marked                                  ! values with such a mark, not those made later
  integer, allocatable :: root_of(:)                 ! 1, 2, ...: an address in this variable
  integer :: rooted                                  ! variables when the addresses were looked at
  logical, allocatable :: is_kept(:)                 ! for each variable: its address can be somewhere else
  integer, parameter :: most_ways = 12
  integer :: way(most_ways), ways                    ! the values that an address may come from

contains

  subroutine open_memory()                           ! dominators are known
    integer :: b
    states = 0
    listed = 0
    marked = values_count
    call grow(has_met, marked + 1)
    do b = 1, marked
      has_met(b) = 0
    end do
    call grow(state_at_end, block_count + 1)
    call grow(list_first, block_count + 1)
    call grow(list_count, block_count + 1)
    call grow(stamp, block_count + 1)
    do b = 1, block_count
      state_at_end(b) = 0
      list_count(b) = -2
      stamp(b) = 0
    end do
    if (has_sparing) call find_kept()
  end subroutine open_memory

  ! No procedure of Fortran keeps the address of an argument that is no target. So the variables of this procedure only change in
  ! calls that get their address, if it is nowhere else
  subroutine find_kept()
    integer :: i, k, v, code, x
    call grow(root_of, marked + 1)
    if (allocated(is_kept)) then
      if (size(is_kept) < variables) deallocate (is_kept)
    end if
    if (.not. allocated(is_kept)) allocate (is_kept(2*variables + 100))
    rooted = variables
    do k = 1, variables
      is_kept(k) = variable_is_shared(k)
    end do
    do v = 1, marked
      root_of(v) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        code = code_of(v)
        if (code == o_add) then
          root_of(v) = root(x_of(v))
          k = root(y_of(v))
          if (root_of(v) /= 0 .and. k /= 0) call keep(y_of(v))
          if (root_of(v) == 0) root_of(v) = k
        else if (code == o_call .or. code == o_call_address) then
          if (scale_of(v) == 1) then
            do k = 1, places_in(v)
              call keep(operand_at(v, k))
            end do
          end if
        else
          do k = 1, places_in(v)
            x = operand_at(v, k)
            if (x == 0) cycle
            if (k == 1 .and. (code == o_load .or. code == o_store)) cycle
            if (k <= 2 .and. (code == o_copy_memory .or. code == o_clear_memory)) cycle
            call keep(x)
          end do
        end if
        v = next_of(v)
      end do
      call keep(end_value(sequence(i)))
    end do
  end subroutine find_kept

  subroutine keep(x)
    integer, intent(in) :: x
    integer :: k
    if (x == 0) return
    k = root(x)
    if (k > 0) is_kept(k) = .true.
  end subroutine keep

  recursive function root(x) result(k)               ! 0: no variable, -1: not known
    integer, intent(in) :: x
    integer :: k, v, other
    k = 0
    if (x == 0) return
    v = final_value(x)
    if (code_of(v) == o_local) then
      k = a_of(v)
      if (k == 0) k = -1
    else if (v <= marked) then
      k = root_of(v)
    else if (code_of(v) == o_add) then
      k = root(x_of(v))
      other = root(y_of(v))
      if (k == 0) k = other
    else if (code_of(v) /= o_constant .and. code_of(v) /= o_address) then
      k = -1
    end if
  end function root

  function is_spared(c, v, from) result(answer)            ! call c leaves alone what load or store v touches
    integer, intent(in) :: c, v, from
    logical :: answer
    integer :: k, i, other
    answer = .false.
    if (.not. has_sparing .or. scale_of(c) == 1) return
    if (scale_of(c) <= -2) answer = is_descriptor((fact_of(v)))
    if (answer) return
    if (scale_of(c) <= -3) then
      k = -3 - scale_of(c)
      do i = k + 1, k + changed(k)
        if (.not. are_distinct((changed(i)), (fact_of(v)), from)) exit
      end do
      answer = i > k + changed(k)
      if (answer) return
    end if
    k = root(x_of(v))
    if (k <= 0 .or. k > rooted) return
    if (is_kept(k)) return
    do i = 1, places_in(c)
      other = root(operand_at(c, i))
      if (other == k .or. other < 0) return
    end do
    answer = .true.
  end function is_spared

  function has_stopped(v) result(answer)             ! in this round, with the address that v had then
    integer, intent(in) :: v
    logical :: answer
    answer = v > marked
    if (.not. answer) answer = has_met(v) == 1
  end function has_stopped

  subroutine new_state(b, by)
    integer, intent(in) :: b, by
    states = states + 1
    call grow(made_by, states)
    call grow(state_before, states)
    call grow(state_block, states)
    made_by(states) = by
    state_before(states) = state
    state_block(states) = b
    state = states
  end subroutine new_state

  subroutine start_state(b)
    integer, intent(in) :: b
    state = 0
    if (above(b) > 0) state = state_at_end(above(b))
    if (state == 0) then
      call new_state(b, 0)
    else if (before_count(b) /= 1) then
      call new_state(b, -b)
    end if
  end subroutine start_state

  subroutine note_effect(v)
    integer, intent(in) :: v
    integer :: code
    code = code_of(v)
    if (.not. has_effect(code)) return
    if (code == o_store .or. code == o_copy_memory .or. code == o_clear_memory) then
      call new_state((block_of(v)), v)
    else if (.not. is_call(code)) then
      call new_state((block_of(v)), 0)
    else if (n_of(v) <= 0) then                      ! mark, take, release and pure functions change nothing
      call new_state((block_of(v)), v)
    end if
  end subroutine note_effect

  subroutine leave_state(b)
    integer, intent(in) :: b
    state_at_end(b) = state
  end subroutine leave_state

  ! Nothing that made this state has changed what the load v finds, so it finds the same in the state before
  function passes(s, v) result(answer)
    integer, intent(in) :: s, v
    logical :: answer
    integer :: b, k, x, c
    answer = .false.
    if (state_before(s) == 0) return
    if (never_changes(v)) then
      answer = .true.
      return
    end if
    if (made_by(s) == 0) then
      answer = is_fixed_object(v, s)
      return
    end if
    if (made_by(s) > 0) then
      answer = are_apart((made_by(s)), v, 0)
      if (.not. answer .and. is_call(code_of(made_by(s)))) answer = is_fixed_object(v, s)
      return
    end if
    b = -made_by(s)
    x = x_of(v)
    if (.not. is_named(x) .and. code_of(x) /= o_constant) then           ! another address in the round before
      if (block_of(x) == 0) return
      if (.not. dominates(block_of(x), above(b))) return
    end if
    if (list_count(b) == -2) call find_list(b)
    if (list_count(b) < 0) return
    do k = list_first(b), list_first(b) + list_count(b) - 1
      c = list(k)
      if (are_apart(c, v, above(b))) cycle
      if (is_call(code_of(c))) then
        if (is_fixed_object(v, s)) cycle
      end if
      if (dominates(b, block_of(c))) then
        if (c <= marked) has_met(c) = 1
      end if
      return
    end do
    answer = .true.
  end function passes

  function is_call(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code == o_call .or. code == o_call_address
  end function is_call

  function never_changes(v) result(answer)           ! the memory of load v
    integer, intent(in) :: v
    logical :: answer
    integer :: f, x, y, steps
    f = fact_of(v)
    do while (f > 0)
      if (fact_object(f) == 3) exit
      f = fact_outside(f)
    end do
    answer = f > 0
    x = final_value(x_of(v))
    do steps = 1, 4                                  ! constant data + places
      if (answer) return
      if (code_of(x) == o_address) answer = is_fixed((a_of(x)))
      if (code_of(x) /= o_add) return
      y = final_value(y_of(x))
      x = final_value(x_of(x))
      if (code_of(y) == o_address) x = y
    end do
  end function never_changes

  ! No call changes what the load v finds between state s and the one before. If a descriptor stays only while an inlined procedure
  ! runs, the state must have been made after its start. The procedure itself can write its descriptor once, at its start
  function is_fixed_object(v, s) result(answer)
    integer, intent(in) :: v, s
    logical :: answer
    integer :: f, b, start
    answer = .false.
    b = state_block(s)
    if (made_by(s) < 0) b = above(b)
    f = fact_of(v)
    do while (f > 0 .and. .not. answer)
      if (iand(fact_object(f), 3) == 3) then
        answer = fact_scope(f) == s_own
        start = final_block((scope_start(fact_scope(f))))
        if (.not. answer .and. is_reached(start) .and. (made_by(s) < 0 .or. b /= start)) answer = dominates(start, b)
      end if
      f = fact_outside(f)
    end do
  end function is_fixed_object

  function bytes_of(v) result(bytes)                 ! that a load or store touches
    integer, intent(in) :: v
    integer :: bytes
    bytes = type_bytes(type_of(v))*max(lanes_of(v), 1)
  end function bytes_of

  subroutine find_list(b)
    integer, intent(in) :: b
    integer :: count, k, p, v, code
    list_count(b) = -1
    list_first(b) = listed + 1
    count = 1
    call grow(waiting, block_count + 1)
    waiting(1) = b
    stamp(above(b)) = b
    do while (count > 0)
      p = waiting(count)
      count = count - 1
      do k = before_first(p), before_first(p) + before_count(p) - 1
        if (stamp(before(k)) == b) cycle
        if (.not. is_open((before(k)), p)) cycle
        stamp(before(k)) = b
        count = count + 1
        waiting(count) = before(k)
        v = first_of(before(k))
        do while (v > 0)
          code = code_of(v)
          if (code == o_store .or. code == o_copy_memory .or. code == o_clear_memory .or. &
              is_call(code) .and. n_of(v) <= 0) then
            if (listed - list_first(b) + 1 >= longest) return
            listed = listed + 1
            call grow(list, listed)
            list(listed) = v
          else if (has_effect(code) .and. .not. is_call(code)) then
            return
          end if
          v = next_of(v)
        end do
      end do
    end do
    list_count(b) = listed - list_first(b) + 1
  end subroutine find_list

  ! Writing operation or call c and load, store v have no byte in common. from: 0, or a block that has to lie in the same run of a scope
  function are_apart(c, v, from) result(answer)
    integer, intent(in) :: c, v, from
    logical :: answer
    integer :: x, y
    integer(int64) :: first, second, bytes
    answer = .false.
    if (is_call(code_of(c))) then                    ! not even an argument is safe: another thread can have waited for the call
      if (n_of(c) < 0) answer = .not. is_of_thread(x_of(v))
      if (.not. answer) answer = is_spared(c, v, from)
      return
    end if
    answer = are_distinct((fact_of(c)), (fact_of(v)), from)
    if (answer) return
    if (code_of(v) == o_load) answer = never_changes(v)
    if (answer) return
    if (code_of(c) == o_store) then                  ! a descriptor has no real numbers
      if (is_real(type_of(c))) answer = is_descriptor((fact_of(v)))
      if (is_real(type_of(v)) .and. .not. answer) answer = is_descriptor((fact_of(c)))
    end if
    if (answer) return
    x = final_value(x_of(c))
    y = final_value(x_of(v))
    first = 0
    if (code_of(c) == o_store) first = n_of(c)
    second = n_of(v)
    if (x /= y) then
      if (is_named(x) .neqv. is_named(y)) then       ! memory that was taken is no variable
        if (is_named(x)) answer = is_taken(y)
        if (is_named(y)) answer = is_taken(x)
      end if
      if (is_of_thread(x) .neqv. is_of_thread(y)) answer = .true.
      if (answer .or. .not. is_named(x) .or. .not. is_named(y)) return
      answer = code_of(x) /= code_of(y) .or. a_of(x) /= a_of(y)
      if (answer) return
      first = first + n_of(x)
      second = second + n_of(y)
    end if
    if (second + bytes_of(v) <= first) answer = .true.
    if (answer) return
    if (code_of(c) == o_store) then
      bytes = bytes_of(c)
    else
      x = y_of(c)
      if (code_of(c) == o_copy_memory) x = z_of(c)
      x = final_value(x)
      if (.not. is_constant(x)) return
      bytes = n_of(x)
      if (bytes < 0) return
    end if
    answer = first + bytes <= second
  end function are_apart

  function is_taken(x) result(answer)                ! an address in memory for the values of a statement, on every way
    integer, intent(in) :: x
    logical :: answer
    integer :: next, v, i
    answer = .false.
    ways = 0
    call note_way(x)
    next = 1
    do while (next <= ways)
      v = way(next)
      next = next + 1
      if (code_of(v) == o_call) then
        if (abs(n_of(v)) /= m_take) return
      else if (code_of(v) == o_load) then            ! take has found it in the record of the thread
        if (.not. is_of_thread(x_of(v))) return
      else if (code_of(v) == o_add) then             ! the address is the first operand, unless a constant took its place
        if (code_of(final_value(y_of(v))) == o_subtract) return
        call note_way(x_of(v))
      else if (code_of(v) == c_phi) then
        do i = x_of(v), x_of(v) + y_of(v) - 1
          call note_way(operand(i))
          if (ways > most_ways) return
        end do
      else
        return
      end if
      if (ways > most_ways) return
    end do
    answer = .true.
  end function is_taken

  ! The record of the thread that fortrt_temporaries keeps, which nothing else can reach. The only function without operands that
  ! always gives the same says where it is
  function is_of_thread(x) result(answer)
    integer, intent(in) :: x
    logical :: answer
    integer :: v
    v = final_value(x)
    answer = code_of(v) == o_call
    if (answer) answer = n_of(v) == m_pure .and. y_of(v) == 0
  end function is_of_thread

  subroutine note_way(x)
    integer, intent(in) :: x
    integer :: v, k
    v = final_value(x)
    do k = 1, ways
      if (way(k) == v) return
    end do
    ways = ways + 1
    if (ways <= most_ways) way(ways) = v
  end subroutine note_way

  function is_real(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    answer = type == t_f32 .or. type == t_f64
  end function is_real

  function is_descriptor(fact) result(answer)        ! the program says so
    integer, intent(in) :: fact
    logical :: answer
    integer :: f
    f = fact
    do while (f > 0)
      if (fact_object(f) == 1) exit
      f = fact_outside(f)
    end do
    answer = f > 0
  end function is_descriptor

  ! A store is unnecessary if a later one in the same block fills its place before anything can read it
  subroutine remove_overwritten()
    integer :: i, v, next
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (code_of(v) == o_store) then
          if (is_overwritten(v)) call unlink(v)
        end if
        v = next
      end do
    end do
  end subroutine remove_overwritten

  function is_overwritten(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: w, step, code
    answer = .false.
    w = next_of(v)
    do step = 1, 60
      if (w == 0) return
      code = code_of(w)
      if (code == o_store) then
        answer = final_value(x_of(w)) == final_value(x_of(v)) .and. n_of(w) == n_of(v) .and. &
                 bytes_of(w) >= bytes_of(v) .and. (z_of(w) == 0 .or. z_of(w) == z_of(v))         ! a mask leaves lanes out
        if (answer) return
      else if (code == o_load) then
        if (.not. are_apart(v, w, 0)) return
      else if (has_effect(code)) then
        return
      end if
      w = next_of(w)
    end do
  end function is_overwritten

  function is_named(x) result(answer)                ! the address of a certain variable
    integer, intent(in) :: x
    logical :: answer
    answer = code_of(x) == o_address .or. (code_of(x) == o_local .and. a_of(x) > 0)
  end function is_named

  ! By what the program says: they belong to different objects of one scope
  function are_distinct(a, b, from) result(answer)
    integer, intent(in) :: a, b, from
    logical :: answer
    integer :: f, g, start
    answer = .false.
    f = a
    do while (f > 0)
      g = b
      do while (g > 0)
        if (fact_scope(f) == fact_scope(g) .and. are_others((fact_object(f)), (fact_object(g)))) then
          answer = fact_scope(f) <= s_own .or. from == 0
          if (answer) return
          start = final_block((scope_start(fact_scope(f))))
          if (is_reached(start)) answer = dominates(start, from)
          if (answer) return
        end if
        g = fact_outside(g)
      end do
      f = fact_outside(f)
    end do
  end function are_distinct

  ! Numbers of objects: 4*k + kind. Kind 0: a variable or a part with its own memory, 1: its descriptor, 2: as 0, but pointers can
  ! reach it. Number 2 is everything that a pointer reaches. 3: a descriptor that stays as it is while the procedure runs. Number 3 is
  ! memory that never changes
  function are_others(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    if (a == 1 .or. b == 1) then                     ! says nothing about the object
      answer = .false.
    else if (a/4 == b/4) then
      answer = iand(a, 1) /= iand(b, 1)
    else if (a == 2 .or. b == 2) then
      answer = iand(a, 3) /= 2 .or. iand(b, 3) /= 2
    else
      answer = .true.
    end if
  end function are_others

end module memory
