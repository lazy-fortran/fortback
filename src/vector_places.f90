! Which memory the rounds of a loop share. What is not known here becomes a question that the program answers itself.
module vector_places
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, o_load, o_store, o_add, o_multiply
  use values, only: code_of, type_of, x_of, y_of, a_of, n_of, block_of, next_of, first_of, fact_of, c_phi, stands_before, &
                    is_constant
  use memory, only: are_distinct, is_named, never_changes
  use vector_loops, only: widest, steps, from_front, is_gathered, is_spread, partner_of, known_step, role_of, r_linear, stride
  implicit none
  private
  public :: find_dependences
  public :: checks, check_store, check_other, is_strict

  integer, parameter :: most_checks = 6
  integer :: checks, check_store(most_checks), check_other(most_checks)
  logical :: is_strict(most_checks)                  ! the other place can be neither shortly in front nor behind
  !$omp threadprivate(checks, check_store, check_other, is_strict)

contains

  subroutine find_dependences(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: v, w
    logical :: is_behind                             ! w stands behind v
    fits = .true.
    checks = 0
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_store) then
        w = first_of(h)
        is_behind = .false.
        do while (w > 0)
          if (code_of(w) == o_load) then
            call compare_places(v, w, h, fits)
          else if (code_of(w) == o_store .and. is_behind) then
            call compare_places(v, w, h, fits)
          end if
          if (.not. fits) return
          if (w == v) is_behind = .true.
          w = next_of(w)
        end do
      end if
      v = next_of(v)
    end do
  end subroutine find_dependences

  subroutine compare_places(s, m, h, fits)           ! store s and another load or store
    integer, intent(in) :: s, m, h
    logical, intent(inout) :: fits
    integer(int64) :: distance, step, gap
    integer :: x, y, first, second
    logical :: is_known
    if (are_distinct((fact_of(s)), (fact_of(m)), h)) return
    if (code_of(m) == o_load .and. never_changes(m)) return
    if (is_gathered(m, h)) then                      ! its places can be anywhere in a table
      x = table_of((x_of(m)))
      y = start_of(x_of(s), h)
      fits = .false.
      if (x == 0) return
      if (is_named(y)) fits = code_of(x) /= code_of(y) .or. a_of(x) /= a_of(y)
      return
    end if
    if (partner_of(s) == m) return
    if (is_spread(s, h) .and. known_step(s) == 0 .or. is_spread(m, h) .and. known_step(m) == 0) then
      fits = .false.
      return
    end if
    call find_distance(s, m, h, distance, is_known)
    if (is_known) then
      if (is_spread(s, h)) then
        step = abs(known_step(s))
        gap = mod(distance, step)                    ! from the store to the next place of the other
        if (gap < 0) gap = gap + step
        if (gap >= 8 .and. step - gap >= type_bytes(type_of(m))) return
        if (abs(distance) >= widest/8*step) return
        if (known_step(s) < 0) distance = -distance
      else if (abs(distance) >= widest) then
        return
      end if
      if (type_bytes(type_of(m)) == type_bytes(type_of(s))) then
        if (distance == 0) return                    ! each lane gets what its own round has stored
        if (code_of(m) == o_load .and. distance > 0 .and. stands_before(m, s)) return
      end if
      fits = .false.
      return
    end if
    x = start_of(x_of(s), h)
    y = start_of(x_of(m), h)
    if (is_named(x) .and. is_named(y)) then
      if (code_of(x) /= code_of(y) .or. a_of(x) /= a_of(y)) return
    end if
    first = first_part(s)
    second = first_part(m)
    if (is_asked(first, second)) return
    if (checks == most_checks) then
      fits = .false.
      return
    end if
    checks = checks + 1
    check_store(checks) = first
    check_other(checks) = second
    is_strict(checks) = .false.
  end subroutine compare_places

  ! From the place of s to that of m in the same round. Both can have a counter of their own, as in u = u + a*p
  subroutine find_distance(s, m, h, distance, is_known)
    integer, intent(in) :: s, m, h
    integer(int64), intent(out) :: distance
    logical, intent(out) :: is_known
    integer(int64) :: first, second
    integer :: x, y
    distance = n_of(m) - n_of(s)
    is_known = x_of(s) == x_of(m)
    if (is_known) return
    if (role_of(x_of(s), h) /= r_linear .or. role_of(x_of(m), h) /= r_linear) return
    if (stride(x_of(s)) /= stride(x_of(m))) return
    x = 0
    y = 0
    first = 0
    second = 0
    is_known = .true.
    call find_begin(x_of(s), h, 10, 1_int64, x, first, is_known)
    call find_begin(x_of(m), h, 10, 1_int64, y, second, is_known)
    if (x /= y .or. x == 0) is_known = .false.
    if (is_known) distance = distance + second - first
  end subroutine find_distance

  ! times*v in the first round is the value base in front of the loop + n
  recursive subroutine find_begin(v, h, depth, times, base, n, is_known)
    integer, intent(in) :: v, h, depth
    integer(int64), intent(in) :: times
    integer, intent(inout) :: base
    integer(int64), intent(inout) :: n
    logical, intent(inout) :: is_known
    if (.not. is_known) return
    if (is_constant(v)) then
      n = n + times*n_of(v)
    else if (depth == 0 .or. type_bytes(type_of(v)) /= 8) then
      is_known = .false.
    else if (code_of(v) == c_phi .and. block_of(v) == h) then
      call find_begin(from_front(v, h), h, depth - 1, times, base, n, is_known)
    else if (code_of(v) == o_add .and. (block_of(v) == h .or. is_constant(y_of(v)))) then
      call find_begin(x_of(v), h, depth - 1, times, base, n, is_known)
      call find_begin(y_of(v), h, depth - 1, times, base, n, is_known)
    else if (code_of(v) == o_multiply .and. is_constant(y_of(v))) then
      call find_begin(x_of(v), h, depth - 1, times*n_of(y_of(v)), base, n, is_known)
    else if (base > 0 .or. times /= 1) then
      is_known = .false.
    else
      base = v
    end if
  end subroutine find_begin

  function first_part(v) result(w)                   ! both parts of a complex number need one question, which begins at the first
    integer, intent(in) :: v
    integer :: w
    w = v
    if (partner_of(v) == 0) return
    if (n_of(partner_of(v)) < n_of(v)) w = partner_of(v)
  end function first_part

  function table_of(v) result(x)                     ! the variable in whose memory the address v lies, 0: not known
    integer, intent(in) :: v
    integer :: x, steps
    x = v
    do steps = 1, 20
      if (is_named(x)) return
      if (code_of(x) /= o_add) exit
      if (is_named(y_of(x))) then
        x = y_of(x)
      else
        x = x_of(x)
      end if
    end do
    x = 0
  end function table_of

  ! A load and a store of the same place need only one question, then for both orders
  function is_asked(s, m) result(answer)
    integer, intent(in) :: s, m
    logical :: answer
    integer :: k
    answer = .true.
    do k = 1, checks
      is_strict(k) = .true.
      if (are_same_places(s, (check_store(k))) .and. are_same_places(m, (check_other(k)))) return
      if (are_same_places(m, (check_store(k))) .and. are_same_places(s, (check_other(k)))) return
    end do
    answer = .false.
  end function is_asked

  function are_same_places(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = x_of(a) == x_of(b) .and. n_of(a) == n_of(b) .and. type_bytes(type_of(a)) == type_bytes(type_of(b))
  end function are_same_places

  function start_of(v, h) result(x)                  ! behind sums and counters: the address in front of the loop
    integer, intent(in) :: v, h
    integer :: x, steps
    x = v
    do steps = 1, 20
      if (code_of(x) == c_phi .and. block_of(x) == h) then
        x = from_front(x, h)
      else if (code_of(x) == o_add) then
        x = x_of(x)
      else
        return
      end if
    end do
  end function start_of

end module vector_places
