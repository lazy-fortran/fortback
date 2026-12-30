! What a load finds: which writing operations came before it, and which of them cannot have changed its place.
module memory
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, o_load, o_store, o_call, o_copy_memory, o_clear_memory, o_local, o_parameter, o_address, o_constant
  use values, only: block_count, code_of, type_of, x_of, y_of, z_of, n_of, a_of, block_of, next_of, first_of, final_value, &
                    has_effect, is_constant, is_reached, unlink, grow, fact_of, fact_scope, fact_object, fact_outside, &
                    scope_start, lanes_of, &
                    final_block, s_own
  use edges, only: sequence, reached_count, above, dominates, before_first, before_count, before
  implicit none
  private
  public :: remove_overwritten
  public :: open_memory, start_state, note_effect, leave_state, state, state_before, made_by, state_block, passes, are_apart, &
            is_named, are_distinct

  ! Each writing operation makes a new state of the memory. Where ways meet, a new one begins, too: made_by is -b for the block b
  integer :: states
  integer :: state                                   ! the present one
  integer, allocatable :: made_by(:), state_before(:)          ! the operation that made a state, 0: a call or the beginning
  integer, allocatable :: state_block(:)
  integer, allocatable :: state_at_end(:)            ! of each block

  ! What writes between the nearest dominator of a block and the block, needed where ways meet
  integer, allocatable :: list_first(:), list_count(:)         ! count -1: too much or unknown, -2: not looked for yet
  integer, allocatable :: list(:), waiting(:), stamp(:)
  integer :: listed
  integer, parameter :: longest = 100

contains

  subroutine open_memory()                           ! dominators are known
    integer :: b
    states = 0
    listed = 0
    call grow(state_at_end, block_count + 1)
    call grow(list_first, block_count + 1)
    call grow(list_count, block_count + 1)
    call grow(stamp, block_count + 1)
    do b = 1, block_count
      state_at_end(b) = 0
      list_count(b) = -2
      stamp(b) = 0
    end do
  end subroutine open_memory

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
    else if (code /= o_call .or. n_of(v) == 0) then  ! mark, take, release and pure functions change nothing
      call new_state((block_of(v)), 0)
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
    if (made_by(s) == 0) return
    if (made_by(s) > 0) then
      answer = are_apart((made_by(s)), v, 0)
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
      if (.not. are_apart(c, v, above(b))) return
    end do
    answer = .true.
  end function passes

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
        stamp(before(k)) = b
        count = count + 1
        waiting(count) = before(k)
        v = first_of(before(k))
        do while (v > 0)
          code = code_of(v)
          if (code == o_store .or. code == o_copy_memory .or. code == o_clear_memory) then
            if (listed - list_first(b) + 1 >= longest) return
            listed = listed + 1
            call grow(list, listed)
            list(listed) = v
          else if (has_effect(code)) then
            if (code /= o_call .or. n_of(v) == 0) return
          end if
          v = next_of(v)
        end do
      end do
    end do
    list_count(b) = listed - list_first(b) + 1
  end subroutine find_list

  ! Writing operation c and load, store v have no byte in common. from: 0, or a block that has to lie in the same run of a scope
  function are_apart(c, v, from) result(answer)
    integer, intent(in) :: c, v, from
    logical :: answer
    integer :: x, y
    integer(int64) :: first, second, bytes
    answer = are_distinct((fact_of(c)), (fact_of(v)), from)
    if (answer) return
    x = final_value(x_of(c))
    y = final_value(x_of(v))
    first = 0
    if (code_of(c) == o_store) first = n_of(c)
    second = n_of(v)
    if (x /= y) then
      if (.not. is_named(x) .or. .not. is_named(y)) return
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
                 bytes_of(w) >= bytes_of(v)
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
  ! reach it. Number 2 is everything that a pointer reaches
  function are_others(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    if (a/4 == b/4) then
      answer = (iand(a, 3) == 1) .neqv. (iand(b, 3) == 1)
    else if (a == 2 .or. b == 2) then
      answer = iand(a, 3) /= 2 .or. iand(b, 3) /= 2
    else
      answer = .true.
    end if
  end function are_others

end module memory
