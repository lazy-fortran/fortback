! The fewer counters a loop has, the fewer registers and additions it needs. Behind the passes that make addresses into counters of
! their own, two passes take counters away again:
!
! drop_counters: a loop often counts its rounds beside an index or an address. The other one alone is enough: the loop ends when it
! has its last value, which is known in front.
!
! share_counters: two addresses that grow by the same number keep their distance. One of them becomes distance + other, which the
! processor adds within the load or store.
module counters
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_i32, t_i64, t_u64, o_load, o_store, o_constant, o_add, o_subtract, o_multiply, &
                o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal, o_convert, &
                o_local, o_parameter
  use values, only: values_count, code_of, type_of, x_of, y_of, a_of, n_of, block_of, first_of, next_of, operand, operand_from, &
                    end_kind, end_value, to_1, to_2, make_value, link_last, link_before, is_constant, is_short, grow, c_phi, &
                    e_jump, e_branch
  use operands, only: count_uses
  use edges, only: above, sequence, reached_count, before_first, before_count, before, loop_head, loop_before
  use loops, only: is_in_loop, is_outside
  implicit none
  private
  public :: drop_counters, share_counters

  integer, allocatable :: uses(:)
  integer, allocatable :: places(:)                  ! uses as the address of a load or store, also with something added
  integer, allocatable :: from_start(:), from_last(:)          ! of a counter: what it gets in front, and in each round
  integer, allocatable :: has_inner(:)               ! for the first block of a loop: 1 if another loop stands in it
  integer, allocatable :: list(:), leader(:)         ! the counters of a loop, leader: 0 none, -1 the counter leads itself
  integer :: counted                                 ! values that these arrays know
  integer :: start_block, last_block                 ! in front of the loop, and the one that leads back to its beginning

contains

  subroutine count_places()
    integer :: i, v, b
    counted = values_count
    call count_uses(uses)
    call grow(places, counted + 1)
    call grow(from_start, counted + 1)
    call grow(from_last, counted + 1)
    call grow(leader, counted + 1)
    do i = 1, counted
      places(i) = 0
      leader(i) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      v = first_of(b)
      do while (v > 0)
        if (is_access(v)) places(x_of(v)) = places(x_of(v)) + 1
        v = next_of(v)
      end do
    end do
  end subroutine count_places

  function is_access(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = code_of(v) == o_load .or. code_of(v) == o_store
  end function is_access

  subroutine find_ways(h, fits)                      ! into the loop h: one from in front and one from its end
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: b
    fits = .false.
    if (before_count(h) /= 2) return
    start_block = before(before_first(h))
    last_block = before(before_first(h) + 1)
    if (is_in_loop(start_block, h)) then
      b = start_block
      start_block = last_block
      last_block = b
    end if
    if (is_in_loop(start_block, h) .or. .not. is_in_loop(last_block, h)) return
    fits = end_kind(start_block) == e_jump
  end subroutine find_ways

  function at_edge(v, from) result(w)                ! what the phi v gets from this block, 0: nothing
    integer, intent(in) :: v, from
    integer :: w, k
    w = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (operand_from(k) == from) w = operand(k)
    end do
  end function at_edge

  function is_index(v) result(answer)                ! also one with 32 bits
    integer, intent(in) :: v
    logical :: answer
    answer = is_counter(v, 4)
  end function is_index

  function is_wide_counter(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = is_counter(v, 8)
  end function is_wide_counter

  function is_counter(v, least_bytes) result(answer) ! a phi that grows by the same number in each round
    integer, intent(in) :: v, least_bytes
    logical :: answer
    integer :: step
    answer = .false.
    if (v > counted .or. type_is_real(type_of(v)) .or. type_bytes(type_of(v)) < least_bytes .or. y_of(v) /= 2) return
    from_start(v) = at_edge(v, start_block)
    from_last(v) = at_edge(v, last_block)
    step = from_last(v)
    if (from_start(v) == 0 .or. step == 0) return
    if (code_of(step) /= o_add) return
    if (x_of(step) /= v) return
    answer = is_constant(y_of(step))
    if (.not. answer) answer = is_outside((y_of(step)), (block_of(v)))
  end function is_counter

  ! ------ One counter for the rounds and an index

  subroutine drop_counters(is_changed)
    logical, intent(out) :: is_changed
    integer :: i, h
    logical :: fits
    is_changed = .false.
    call count_places()
    do i = 1, reached_count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      call find_ways(h, fits)
      if (fits) call drop_counter(h, is_changed)
    end do
  end subroutine drop_counters

  subroutine drop_counter(h, is_changed)
    integer, intent(in) :: h
    logical, intent(inout) :: is_changed
    integer :: test, next, rounds, step, best, v, type, last_value, count
    integer(int64) :: n, by, most, known
    if (end_kind(last_block) /= e_branch) return
    test = end_value(last_block)
    if (test > counted) return
    next = x_of(test)
    if (next == 0) return
    if (code_of(next) /= o_add) return
    rounds = x_of(next)
    if (code_of(rounds) /= c_phi) return
    if (block_of(rounds) /= h) return
    if (.not. is_wide_counter(rounds)) return
    if (from_last(rounds) /= next .or. .not. is_constant(y_of(next))) return
    if (uses(rounds) /= 1 .or. uses(next) /= 2 .or. uses(test) /= 1) return
    call find_rounds(test, next, rounds, h, known, by)
    if (known == 0 .and. by == 0) return
    most = 1024                                      ! so that the index has its last value only once
    if (known > 0) most = 1073741824_int64
    best = 0                                         ! the index with most other uses
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (v /= rounds .and. is_index(v)) then
        step = from_last(v)
        if (is_constant(y_of(step))) then
          n = n_of(y_of(step))
          if (type_bytes(type_of(v)) == 4) then
            if (n > 1024 .or. known > 1048576) n = 0             ! the last value fits into 32 bits
          end if
          if (n > 0 .and. n <= most .and. uses(v) >= 2) then
            if (by > 1) then                         ! the distance of the other counter is a multiple of this
              if (mod(n, by) /= 0) n = 0
            end if
            if (n == 0) then
              v = next_of(v)
              cycle
            end if
            if (best == 0) then
              best = v
            else if (uses(v) > uses(best)) then
              best = v
            end if
          end if
        end if
      end if
      v = next_of(v)
    end do
    if (best == 0) return
    type = type_of(best)
    step = from_last(best)
    n = n_of(y_of(step))
    if (known > 0) then
      last_value = number(start_block, 0, type, known*n)
    else
      last_value = from_start(rounds)
      if (by > 0) then
        n = n/by
        count = y_of(test)
        last_value = made(start_block, 0, o_subtract, t_i64, count, last_value)
      end if
      if (type_bytes(type) == 4) then
        last_value = made(start_block, 0, o_convert, type, last_value, 0)
        a_of(last_value) = t_i64
      end if
      if (n > 1) last_value = made(start_block, 0, o_multiply, type, last_value, number(start_block, 0, type, n))
    end if
    last_value = made(start_block, 0, o_add, type, last_value, (from_start(best)))
    v = make_value(o_not_equal, t_i32, step, last_value, 0_int64)
    if (to_1(last_block) /= h) code_of(v) = o_equal
    a_of(v) = type
    if (block_of(step) == last_block .or. block_of(test) /= last_block) then
      call link_last(last_block, v)
    else
      call link_before(v, test)
    end if
    end_value(last_block) = v
    is_changed = .true.
  end subroutine drop_counter

  ! How often the loop runs. known: this number, if it is fixed. by = -1: as often as the counter says at the beginning, by > 0: the
  ! counter grows by this number until it is equal to a value from in front. Both 0: none of these
  subroutine find_rounds(test, next, rounds, h, known, by)
    integer, intent(in) :: test, next, rounds, h
    integer(int64), intent(out) :: known, by
    integer(int64) :: step, distance
    integer :: code, limit
    known = 0
    by = 0
    step = n_of(y_of(next))
    if (step == -1) then
      if (goes_on(test, next, last_block, h)) then
        if (is_positive((from_start(rounds)), start_block)) by = -1
      end if
      return
    end if
    code = code_of(test)
    if (to_1(last_block) == to_2(last_block) .or. step < 1 .or. step > 1024) return
    if (to_1(last_block) /= h) then                  ! then the loop ends if the answer is yes
      select case (code)
      case (o_equal)
        code = o_not_equal
      case (o_greater_equal)
        code = o_less
      case (o_greater)
        code = o_less_equal
      case default
        return
      end select
    end if
    limit = y_of(test)
    if (type_is_real(a_of(test)) .or. type_bytes(a_of(test)) /= 8) return
    if (code == o_not_equal .and. .not. is_constant(limit)) then
      if (is_outside(limit, h)) by = step
      return
    end if
    if (.not. is_constant(limit) .or. .not. is_constant(from_start(rounds))) return
    if (abs(n_of(limit)) > 2147483648_int64 .or. abs(n_of(from_start(rounds))) > 2147483648_int64) return
    if (a_of(test) == t_u64 .and. min(n_of(limit), n_of(from_start(rounds))) < 0) return
    distance = n_of(limit) - n_of(from_start(rounds))
    select case (code)
    case (o_not_equal)
      if (distance > 0 .and. mod(distance, step) == 0) known = distance/step
    case (o_less)
      known = max(1_int64, (distance + step - 1)/step)
    case (o_less_equal)
      known = max(1_int64, (distance + step)/step)
    end select
  end subroutine find_rounds

  function goes_on(test, v, b, to) result(answer)    ! the branch of block b leads to another one exactly if v > 0
    integer, intent(in) :: test, v, b, to
    logical :: answer
    answer = .false.
    if (code_of(test) /= o_greater .and. code_of(test) /= o_less_equal) return
    if (x_of(test) /= v .or. to_1(b) == to_2(b) .or. .not. is_constant(y_of(test))) return
    if (a_of(test) /= t_i32 .and. a_of(test) /= t_i64) return
    if (n_of(y_of(test)) /= 0) return
    if (code_of(test) == o_greater) answer = to_1(b) == to
    if (code_of(test) == o_less_equal) answer = to_2(b) == to
  end function goes_on

  function is_positive(v, b) result(answer)          ! at the end of block b
    integer, intent(in) :: v, b
    logical :: answer
    integer :: p, s, k, test, narrow
    answer = .false.
    if (is_constant(v)) then
      answer = n_of(v) > 0 .and. is_short(n_of(v))
      return
    end if
    narrow = v
    if (code_of(v) == o_convert) then
      if (a_of(v) == t_i32) narrow = x_of(v)
    end if
    p = b
    do k = 1, 6                                      ! a branch on the way here that only leads here if v > 0
      s = p
      p = above(s)
      if (p == 0) return
      if (end_kind(p) /= e_branch .or. before_count(s) /= 1) cycle
      test = end_value(p)
      answer = goes_on(test, v, p, s)
      if (.not. answer) answer = goes_on(test, narrow, p, s)
      if (answer) return
    end do
  end function is_positive

  ! ------ One counter for several addresses

  subroutine share_counters(is_changed)              ! in the innermost loops
    logical, intent(out) :: is_changed
    integer :: i, h, count, v
    logical :: fits
    is_changed = .false.
    call count_places()
    call find_inner_loops()
    do i = 1, reached_count                          ! an address and a sum that is only an address
      v = first_of(sequence(i))
      do while (v > 0)
        if (code_of(v) == o_add .and. loop_head(sequence(i)) > 0) call count_place(v, (loop_head(sequence(i))))
        v = next_of(v)
      end do
    end do
    do i = 1, reached_count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (has_inner(h) == 1) cycle
      call find_ways(h, fits)
      if (.not. fits) cycle
      call choose_leaders(h, count)
      if (count == 0) cycle
      call use_leaders(h)
      is_changed = .true.
    end do
  end subroutine share_counters

  subroutine find_inner_loops()
    integer :: i, h
    call grow(has_inner, maximum_block() + 1)
    do i = 1, reached_count
      has_inner(sequence(i)) = 0
    end do
    do i = 1, reached_count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (loop_before(h) > 0) has_inner(loop_before(h)) = 1
    end do
  end subroutine find_inner_loops

  function maximum_block() result(most)
    integer :: most, i
    most = 0
    do i = 1, reached_count
      most = max(most, (sequence(i)))
    end do
  end function maximum_block

  subroutine count_place(v, h)
    integer, intent(in) :: v, h
    integer :: p
    if (uses(v) == 0 .or. places(v) /= uses(v)) return
    p = counter_in(v, h)
    if (p > 0) places(p) = places(p) + 1
  end subroutine count_place

  function counter_in(v, h) result(p)                ! the phi of h in the sum v, if the other part is known in front, otherwise 0
    integer, intent(in) :: v, h
    integer :: p, other
    p = x_of(v)
    other = y_of(v)
    if (.not. is_phi_of(p, h)) then
      p = y_of(v)
      other = x_of(v)
    end if
    if (.not. is_phi_of(p, h)) then
      p = 0
    else if (is_constant(other)) then
      p = 0
    else if (.not. is_outside(other, h)) then
      p = 0
    end if
  end function counter_in

  function is_phi_of(v, h) result(answer)
    integer, intent(in) :: v, h
    logical :: answer
    answer = code_of(v) == c_phi .and. block_of(v) == h
  end function is_phi_of

  subroutine choose_leaders(h, count)
    integer, intent(in) :: h
    integer, intent(out) :: count                    ! of the counters that follow another one
    integer :: v, total, i, k, best
    total = 0
    count = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) exit
      if (is_wide_counter(v)) then
        total = total + 1
        call grow(list, total)
        list(total) = v
      end if
      v = next_of(v)
    end do
    do i = 1, total
      v = list(i)
      if (leader(v) /= 0 .or. .not. is_only_address(v)) cycle
      best = 0
      do k = 1, total
        if (k == i .or. leader(list(k)) > 0) cycle
        if (factor_of(v, (list(k))) == 0) cycle
        if (best > 0) then
          if (.not. is_better((list(k)), best)) cycle
        end if
        best = list(k)
      end do
      if (best == 0) cycle
      leader(v) = best
      leader(best) = -1
      count = count + 1
    end do
  end subroutine choose_leaders

  function is_only_address(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = uses(v) == places(v) + 1 .and. uses(from_last(v)) == 1
  end function is_only_address

  function factor_of(v, by) result(n)                ! v grows n times as fast as the other counter, 0: n is no factor of an address
    integer, intent(in) :: v, by
    integer :: n, a, b
    integer(int64) :: first, second
    n = 0
    a = y_of(from_last(v))
    b = y_of(from_last(by))
    if (a == b) n = 1
    if (n == 1 .or. .not. is_constant(a) .or. .not. is_constant(b)) return
    first = n_of(a)
    second = n_of(b)
    if (first == second) n = 1
    if (first == 2*second) n = 2
    if (first == 4*second) n = 4
    if (first == 8*second) n = 8
  end function factor_of

  function is_better(v, best) result(answer)         ! one that stays anyway, otherwise the slowest
    integer, intent(in) :: v, best
    logical :: answer
    logical :: stays, best_stays
    stays = leader(v) == -1 .or. .not. is_only_address(v)
    best_stays = leader(best) == -1 .or. .not. is_only_address(best)
    if (stays .neqv. best_stays) then
      answer = stays
    else
      answer = factor_of(best, v) > 1
    end if
  end function is_better

  subroutine use_leaders(h)
    integer, intent(in) :: h
    integer :: i, v, x, p, other
    do i = 1, reached_count
      if (loop_head(sequence(i)) /= h) cycle
      v = first_of(sequence(i))
      do while (v > 0)
        if (is_access(v)) then
          x = x_of(v)
          p = 0
          other = 0
          if (x <= counted) then
            if (is_phi_of(x, h)) then
              p = x
            else if (code_of(x) == o_add) then
              p = counter_in(x, h)
              if (p > 0) other = x_of(x) + y_of(x) - p
            end if
          end if
          if (p > 0) then
            if (leader(p) > 0) then
              x = shared(p, other, v)                ! new values can move the arrays
              x_of(v) = x
            end if
          end if
        end if
        v = next_of(v)
      end do
    end do
  end subroutine use_leaders

  function shared(p, other, v) result(w)             ! the address p + other for the load or store v
    integer, intent(in) :: p, other, v
    integer :: w, by, n, start, now, base
    by = leader(p)
    n = factor_of(p, by)
    start = from_start(by)
    if (n > 1) start = made(start_block, 0, o_multiply, t_i64, start, number(start_block, 0, t_i64, int(n, int64)))
    w = made(start_block, 0, o_subtract, t_u64, (from_start(p)), start)
    if (other > 0) then
      base = other
      if (code_of(other) == o_local .or. code_of(other) == o_parameter) then
        base = made(start_block, 0, (code_of(other)), (type_of(other)), 0, 0)
        n_of(base) = n_of(other)
      end if
      w = made(start_block, 0, o_add, t_u64, base, w)
    end if
    now = by
    if (n > 1) now = made(block_of(v), v, o_multiply, t_i64, now, number((block_of(v)), v, t_i64, int(n, int64)))
    w = made((block_of(v)), v, o_add, t_u64, w, now)
  end function shared

  function made(b, before, code, type, x, y) result(v)         ! before 0: at the end of block b
    integer, intent(in) :: b, before, code, type, x, y
    integer :: v
    v = make_value(code, type, x, y, 0_int64)
    if (before > 0) call link_before(v, before)
    if (before == 0) call link_last(b, v)
  end function made

  function number(b, before, type, n) result(v)
    integer, intent(in) :: b, before, type
    integer(int64), intent(in) :: n
    integer :: v
    v = make_value(o_constant, type, 0, 0, n)
    if (before > 0) call link_before(v, before)
    if (before == 0) call link_last(b, v)
  end function number

end module counters
