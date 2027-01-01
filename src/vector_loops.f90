! Loops that can do several rounds at once: one block that counts its rounds, and the role of each value in a round.
module vector_loops
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: t_f32, t_f64, type_bytes, type_is_real, t_none, t_i32, t_i64, o_constant, o_address, o_parameter, o_load, o_store, &
                o_add, o_subtract, o_multiply, o_divide, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_equal, o_not_equal, &
                o_greater_equal, o_greater, o_less, o_less_equal, o_convert, o_square_root, o_negate, o_call
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, a_of, n_of, block_of, next_of, operand, operand_from, &
                    first_of, end_value, to_1, has_list, is_constant, grow, grow_long, c_phi, c_select, c_bits, c_rare, &
                    wide_form, m_pure, is_distant, fact_of
  use edges, only: sequence, reached_count
  use memory, only: are_distinct
  use processor, only: has_free_sums
  implicit none
  private
  public :: find_counter, from_round, from_front, count_uses, role_of, find_roles, as_vector, minus_zero, part_sum, is_worth_it
  public :: widest, r_fixed, r_linear, r_vector, r_mask, r_sum, r_ordered, most_terms, role, need, lane, stride, twin, wide, uses
  public :: is_gathered, is_spread, partner_of, last_value, begun, kept, are_counted, rest, counter, limit, first_step
  public :: needs_last, needs_sums, steps, step_value, step_bytes, r_strided, step_of, known_step

  integer :: widest = 32                             ! bytes of a register
  !$omp threadprivate(widest)
  integer, parameter :: r_other = 0, r_fixed = 1, r_linear = 2, r_vector = 3, r_mask = 4, r_control = 5, r_sum = 6
  integer, parameter :: r_ordered = 7                ! a sum of real numbers that keeps the order of its terms, one after the other
  integer, parameter :: r_strided = 8                ! it grows by step_of*stride, where step_of is known in front of the loop
  integer, allocatable :: role(:), need(:), lane(:)  ! need: lowest bits that others look at, for a mask bytes. lane: bytes of one
  integer(int64), allocatable :: stride(:)           ! of a linear value: how much it grows in a round
  integer, allocatable :: step_of(:)
  integer, allocatable :: partner_of(:)              ! see find_partners, 0: none
  integer, allocatable :: twin(:), wide(:)           ! of a value of the loop: the scalar and the vector value in the new one
  integer, allocatable :: uses(:), inner(:)
  integer, allocatable :: last_value(:)              ! of a linear phi: behind the new loop
  integer, allocatable :: begun(:)                   ! of a linear value: the scalar one in the first copy of a round
  integer, allocatable :: kept(:)                    ! of a fixed value of the loop: the one made in front of the new loop
  integer :: known                                   ! values for which the arrays have room
  logical :: are_counted
  integer :: rest, next_rest                         ! the counter of the loop: phi and what follows. 0: it grows, and it is
  integer :: counter, limit                          ! this phi. The loop goes on as long as counter + first_step < limit
  integer(int64) :: first_step
  logical :: needs_last                              ! something behind the loop uses values of the last round
  logical :: needs_sums                              ! or only sums over all rounds
  integer, parameter :: most_steps = 6, most_terms = 8
  integer :: steps, step_value(most_steps)           ! what addresses grow by in a round, only known at run time, and the bytes
  integer(int64) :: step_bytes(most_steps)           ! of an element, which it has to be
  !$omp threadprivate(role, need, lane, stride, partner_of, twin, wide, uses, inner, last_value, begun, kept, known, are_counted, rest, next_rest)
  !$omp threadprivate(step_of, counter, limit, first_step, needs_last, needs_sums, steps, step_value, step_bytes)

contains

  ! Either rest = rest - 1, once more if it is still greater than 0. Or a counter that grows by 1 up to a limit: then rest is 0
  subroutine find_counter(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: c, v, k, stay
    fits = .false.
    rest = 0
    next_rest = 0
    c = end_value(h)
    if (code_of(c) < o_not_equal .or. code_of(c) > o_greater_equal .or. block_of(c) /= h) return
    if (a_of(c) /= t_i32 .and. a_of(c) /= t_i64) return
    stay = code_of(c)
    if (to_1(h) /= h) stay = opposite(stay)
    v = x_of(c)
    k = v
    first_step = 0
    if (code_of(v) == o_add) then
      if (.not. is_constant(y_of(v))) return
      first_step = n_of(y_of(v))
      k = x_of(v)
    end if
    if (code_of(k) /= c_phi .or. block_of(k) /= h) return
    if (y_of(k) /= 2) return
    if (stay == o_greater .and. is_constant(y_of(c)) .and. first_step == -1) then
      if (n_of(y_of(c)) /= 0 .or. from_round(k, h) /= v) return
      rest = k
      next_rest = v
    else if (stay == o_less .or. stay == o_less_equal .or. stay == o_not_equal) then
      limit = y_of(c)
      if (abs(first_step) > 1000) return
      v = from_round(k, h)
      if (code_of(v) /= o_add) return
      if (x_of(v) /= k .or. .not. is_constant(y_of(v))) return
      if (n_of(y_of(v)) /= 1) return
      if (stay == o_less_equal) first_step = first_step - 1
      counter = k
    else
      return
    end if
    fits = .true.
  end subroutine find_counter

  function opposite(code) result(other)
    integer, intent(in) :: code
    integer :: other
    other = o_equal
    if (code == o_equal) other = o_not_equal
    if (code == o_less) other = o_greater_equal
    if (code == o_less_equal) other = o_greater
    if (code == o_greater) other = o_less_equal
    if (code == o_greater_equal) other = o_less
  end function opposite

  function from_round(v, h) result(x)                ! what the phi v gets from the round before
    integer, intent(in) :: v, h
    integer :: x, k
    k = x_of(v)
    if (operand_from(k) /= h) k = k + 1
    x = operand(k)
  end function from_round

  function from_front(v, h) result(x)
    integer, intent(in) :: v, h
    integer :: x, k
    k = x_of(v)
    if (operand_from(k) == h) k = k + 1
    x = operand(k)
  end function from_front

  subroutine count_uses()
    integer :: i, v
    are_counted = .true.
    known = values_count
    call grow(role, known + 1)
    call grow(need, known + 1)
    call grow(lane, known + 1)
    call grow_long(stride, known + 1)
    call grow(twin, known + 1)
    call grow(step_of, known + 1)
    call grow(partner_of, known + 1)
    call grow(wide, known + 1)
    call grow(uses, known + 1)
    call grow(last_value, known + 1)
    call grow(kept, known + 1)
    call grow(begun, known + 1)
    call grow(inner, known + 1)
    do i = 1, known
      uses(i) = 0
      inner(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call count_of(v, uses)
        v = next_of(v)
      end do
      v = end_value(sequence(i))
      if (v > 0) uses(v) = uses(v) + 1
    end do
  end subroutine count_uses

  subroutine count_of(v, counts)                     ! the operands of v
    integer, intent(in) :: v
    integer, intent(inout) :: counts(:)
    integer :: k, x
    if (has_list(code_of(v))) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        x = operand(k)
        if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
      end do
    else
      x = x_of(v)
      if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
      x = y_of(v)
      if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
    end if
    x = z_of(v)
    if (x > 0 .and. x <= known) counts(x) = counts(x) + 1
  end subroutine count_of

  function role_of(v, h) result(r)
    integer, intent(in) :: v, h
    integer :: r
    r = r_fixed
    if (block_of(v) /= h) return
    if (code_of(v) == o_constant .or. (code_of(v) >= o_address .and. code_of(v) <= o_parameter)) return
    r = role(v)
  end function role_of

  subroutine find_roles(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: v, results
    fits = .false.
    v = first_of(h)
    do while (v > 0)
      if (v > known) return
      inner(v) = 0
      need(v) = 0
      lane(v) = 0
      role(v) = r_other
      twin(v) = 0
      wide(v) = 0
      kept(v) = 0
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      call count_of(v, inner)
      v = next_of(v)
    end do
    v = end_value(h)
    if (v > known .or. block_of(v) /= h) return
    inner(v) = inner(v) + 1
    if (inner(v) /= 1) return
    if (rest > 0) then
      if (inner(rest) /= 1 .or. inner(next_rest) /= 2) return
    end if
    steps = 0
    results = 0
    needs_last = .false.
    needs_sums = .false.
    v = first_of(h)
    do while (v > 0)
      if (v == rest .or. v == next_rest .or. v == end_value(h)) then
        role(v) = r_control
      else if (code_of(v) == c_phi) then
        call find_role_of_phi(v, h)
      else if (role_of(v, h) /= r_fixed) then
        if (role(v) == r_other) call find_role_of(v, h)
      end if
      if (role_of(v, h) == r_other) return
      if (code_of(v) == o_store .or. role(v) == r_sum .or. role(v) == r_ordered) results = results + 1
      v = next_of(v)
    end do
    fits = results > 0
    if (.not. fits) return
    v = first_of(h)
    do while (v > 0)
      if (uses(v) /= inner(v)) then
        needs_sums = .true.
        if (.not. is_whole_sum(v, h)) needs_last = .true.
      end if
      v = next_of(v)
    end do
    call find_partners(h)
    if (.not. needs_last) needs_last = reads_further(h)
  end subroutine find_roles

  function is_whole_sum(v, h) result(answer)         ! v is what a sum has at the end of a round
    integer, intent(in) :: v, h
    logical :: answer
    integer :: p
    answer = .false.
    if (inner(v) /= 1) return
    p = first_of(h)
    do while (p > 0)
      if (code_of(p) /= c_phi) return
      if (role(p) == r_sum .or. role(p) == r_ordered) answer = from_round(p, h) == v
      if (answer) return
      p = next_of(p)
    end do
  end function is_whole_sum

  function known_step(v) result(step)                ! of a load or store. 0: only known at run time
    integer, intent(in) :: v
    integer(int64) :: step
    step = 0
    if (role(x_of(v)) /= r_strided) step = stride(x_of(v))
  end function known_step

  ! A load of every second number reads the one behind the last, too. It is there if one more round follows
  function reads_further(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: v
    answer = .true.
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_load .and. is_spread(v, h)) then
        if (known_step(v) == 16 .and. partner_of(v) == 0) return
      end if
      v = next_of(v)
    end do
    answer = .false.
  end function reads_further

  ! A load or store of 8 bytes whose place goes on by a number of bytes that is not its own size, or not known
  function is_spread(v, h) result(answer)
    integer, intent(in) :: v, h
    logical :: answer
    integer(int64) :: step
    answer = .false.
    if (code_of(v) /= o_load .and. code_of(v) /= o_store) return
    if (type_bytes(type_of(v)) /= 8 .or. z_of(v) /= 0 .or. a_of(v) /= 0) return
    answer = role_of((x_of(v)), h) == r_strided
    if (answer .or. role_of((x_of(v)), h) /= r_linear) return
    step = stride(x_of(v))
    answer = step == -8 .or. abs(step) >= 16 .and. iand(step, 7_int64) == 0
  end function is_spread

  ! Two loads or stores whose places are 8 bytes apart, as the parts of complex numbers, and do not meet in other rounds, go together,
  ! loads at the first one and stores at the second one. What stands between them must use other memory in every round
  subroutine find_partners(h)
    integer, intent(in) :: h
    integer :: v, w
    v = first_of(h)
    do while (v > 0)
      partner_of(v) = 0
      v = next_of(v)
    end do
    v = first_of(h)
    do while (v > 0)
      if (is_spread(v, h) .and. partner_of(v) == 0) then
        w = next_of(v)
        do while (w > 0)
          if ((code_of(w) == o_load .or. code_of(w) == o_store) .and. partner_of(w) == 0) then
            if (are_partners(v, w, h)) then
              if (can_meet(v, w, h)) then
                partner_of(v) = w
                partner_of(w) = v
              end if
              exit
            end if
          end if
          w = next_of(w)
        end do
      end if
      v = next_of(v)
    end do
  end subroutine find_partners

  function can_meet(v, w, h) result(answer)          ! the load w can go up to v, or the store v down to w
    integer, intent(in) :: v, w, h
    logical :: answer
    integer :: i, moved
    answer = .false.
    moved = w
    if (code_of(v) == o_store) moved = v
    i = next_of(v)
    do while (i /= w)
      if (code_of(i) == o_store .or. (code_of(i) == o_load .and. code_of(v) == o_store)) then
        if (.not. are_separate(i, moved, h)) return
      end if
      i = next_of(i)
    end do
    answer = .true.
  end function can_meet

  function are_separate(v, w, h) result(answer)      ! equal steps from the same beginning never lead to the same place
    integer, intent(in) :: v, w, h
    logical :: answer
    integer(int64) :: step, gap
    answer = .false.
    if (are_distinct((fact_of(v)), (fact_of(w)), h)) then
      answer = .true.
      return
    end if
    if (x_of(v) /= x_of(w) .or. .not. is_spread(v, h) .or. .not. is_spread(w, h)) return
    step = abs(known_step(v))
    if (step == 0) return
    gap = mod(abs(n_of(v) - n_of(w)), step)
    answer = gap >= type_bytes(type_of(v)) .and. gap >= type_bytes(type_of(w)) .and. &
             step - gap >= type_bytes(type_of(v)) .and. step - gap >= type_bytes(type_of(w))
  end function are_separate

  function are_partners(v, w, h) result(answer)
    integer, intent(in) :: v, w, h
    logical :: answer
    answer = .false.
    if (code_of(v) /= code_of(w) .or. x_of(v) /= x_of(w)) return
    if (.not. is_spread(v, h) .or. .not. is_spread(w, h)) return
    answer = known_step(v) /= -8 .and. abs(n_of(v) - n_of(w)) == 8
  end function are_partners

  ! How much memory the loads and stores of a round use from this address on, as the two parts of a complex number. 0: none
  function bytes_at(v, h) result(bytes)
    integer, intent(in) :: v, h
    integer(int64) :: bytes, first, behind
    integer :: w, x, place
    bytes = 0
    place = 0
    first = 0
    behind = 0
    w = first_of(h)
    do while (w > 0)
      if (code_of(w) == o_load .or. code_of(w) == o_store) then
        x = x_of(w)
        if (code_of(x) == o_add .and. x /= v) then
          if (y_of(x) == v) x = v
          if (x /= v) x = x_of(x)
        end if
        if (x == v .and. place == 0) then
          place = x_of(w)
          bytes = type_bytes(type_of(w))
          first = n_of(w)
          behind = first + bytes
        else if (x == v .and. x_of(w) == place .and. bytes == 8 .and. type_bytes(type_of(w)) == 8) then
          first = min(first, n_of(w))
          behind = max(behind, n_of(w) + 8)
        end if
      end if
      w = next_of(w)
    end do
    if (behind - first <= 64) bytes = behind - first
  end function bytes_at

  subroutine find_role_of_phi(v, h)                  ! a counter, or a sum over the rounds
    integer, intent(in) :: v, h
    integer :: next, other
    if (y_of(v) /= 2) return
    if (type_bytes(type_of(v)) < 4) return
    next = from_round(v, h)
    if (next == 0) return
    if (block_of(next) /= h) return
    if (type_is_real(type_of(v))) then               ! only if the language leaves the order of the additions open
      if (code_of(next) /= o_add .or. n_of(next) /= 1 .or. .not. has_free_sums) then
        call find_ordered_sum(v, next, h)
        return
      end if
    end if
    if (code_of(next) == o_add .and. x_of(next) == v .and. .not. type_is_real(type_of(v))) then
      if (is_constant(y_of(next))) then
        role(v) = r_linear
        stride(v) = n_of(y_of(next))
        return
      end if
      if (type_bytes(type_of(v)) == 8) then
        if (is_written_step((y_of(next)), h)) then
          call set_strided(v, (y_of(next)), 1_int64)
          call set_strided(next, (y_of(next)), 1_int64)
          return
        end if
        stride(v) = bytes_at(v, h)
        if (stride(v) > 0) then
          if (block_of(y_of(next)) == h .or. steps == most_steps) return
          role(v) = r_linear
          steps = steps + 1
          step_value(steps) = y_of(next)
          step_bytes(steps) = stride(v)
          role(next) = r_linear
          stride(next) = stride(v)
          return
        else if (uses(v) > 1 .and. block_of(y_of(next)) /= h) then       ! otherwise it is a sum
          call set_strided(v, (y_of(next)), 1_int64)
          call set_strided(next, (y_of(next)), 1_int64)
          return
        end if
      end if
    end if
    if (code_of(next) /= o_add .and. code_of(next) /= o_and .and. code_of(next) /= o_or .and. code_of(next) /= o_xor) return
    if (x_of(next) /= v .and. y_of(next) /= v) return
    other = x_of(next)
    if (other == v) other = y_of(next)
    if (other == v .or. uses(v) /= 1 .or. inner(next) /= 1) return
    role(v) = r_sum
    role(next) = r_sum                               ! its other operand is judged when the lanes are found
  end subroutine find_role_of_phi

  subroutine set_strided(v, step, times)
    integer, intent(in) :: v, step
    integer(int64), intent(in) :: times
    role(v) = r_strided
    step_of(v) = step
    stride(v) = times
  end subroutine set_strided

  ! The program itself has written this distance, as n in a(i*n): then it is rarely the next element, as it is for a dummy array, whose
  ! descriptor has the distance in bytes. The front end marks those between rows
  function is_written_step(step, h) result(answer)
    integer, intent(in) :: step, h
    logical :: answer
    answer = is_distant(step) == 1 .and. block_of(step) /= h
    if (code_of(step) /= o_multiply .or. block_of(step) == h) return
    if (is_constant(y_of(step))) answer = n_of(y_of(step)) /= 0 .and. mod(n_of(y_of(step)), 8_int64) == 0
  end function is_written_step

  ! v + a + b - c ...: the terms come from lanes, but nothing else uses the sums between them
  subroutine find_ordered_sum(v, next, h)
    integer, intent(in) :: v, next, h
    integer :: w, terms
    if (type_of(v) /= t_f64 .or. uses(v) /= 1) return
    w = next
    do terms = 1, most_terms
      if (code_of(w) /= o_add .and. code_of(w) /= o_subtract .or. block_of(w) /= h) return
      if (inner(w) /= 1 .or. w /= next .and. uses(w) /= 1) return
      w = sum_before(w, v)
      if (w == 0) return
      if (w == v) exit
    end do
    if (w /= v) return
    role(v) = r_ordered
    w = next
    do while (w /= v)
      role(w) = r_ordered
      w = sum_before(w, v)
    end do
  end subroutine find_ordered_sum

  function sum_before(w, phi) result(x)              ! the operand of w that leads to the phi. 0: none
    integer, intent(in) :: w, phi
    integer :: x
    x = x_of(w)
    if (x == phi) return
    if (y_of(w) == phi) then
      x = phi
      if (code_of(w) == o_subtract) x = 0
    else if (code_of(x) /= o_add .and. code_of(x) /= o_subtract) then
      x = 0
    end if
  end function sum_before

  ! x: the sum that the ordered sum w goes on from, term: what it adds or subtracts
  subroutine part_sum(w, h, x, term)
    integer, intent(in) :: w, h
    integer, intent(out) :: x, term
    x = x_of(w)
    term = y_of(w)
    if (role_of(x, h) == r_ordered) return
    x = y_of(w)
    term = x_of(w)
  end subroutine part_sum

  ! Each lane taken for an ordered sum costs an operation, so that there has to be more to calculate
  function is_worth_it(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: v, work, terms, gathered
    work = 0
    gathered = 0
    terms = 0
    v = first_of(h)
    do while (v > 0)
      if (role(v) == r_ordered .and. code_of(v) /= c_phi) terms = terms + 1
      if (role(v) == r_vector .and. code_of(v) /= o_load) then
        work = work + 1
        if (code_of(v) == o_call .or. code_of(v) == o_divide .or. code_of(v) == o_square_root) work = work + 3
      end if
      if (is_gathered(v, h)) gathered = gathered + 1
      v = next_of(v)
    end do
    answer = (terms == 0 .or. work >= 3*terms) .and. (gathered == 0 .or. work >= 6*gathered)
  end function is_worth_it

  subroutine find_role_of(v, h)
    integer, intent(in) :: v, h
    integer :: code, x, y
    code = code_of(v)
    if (code == o_load .or. code == o_store) then
      x = role_of((x_of(v)), h)
      if (x == r_fixed .and. code == o_load) role(v) = r_fixed          ! no store of the loop may meet it, see ask_memory
      if (is_gathered(v, h)) role(v) = r_vector
      if (x /= r_linear .and. x /= r_strided) return
      if (.not. is_spread(v, h)) then
        if (x == r_strided) return
        if (stride(x_of(v)) /= type_bytes(type_of(v))) return
      end if
      if (code == o_store) then
        y = as_vector(role_of((y_of(v)), h))
        if (y /= r_vector .and. y /= r_fixed) return
        if (z_of(v) > 0) then                        ! only the rounds with this condition store
          if (role_of((z_of(v)), h) /= r_mask) return
        end if
      end if
      role(v) = r_vector
      return
    end if
    if (code == o_call) then
      call find_role_of_call(v, h)
      return
    end if
    if (has_list(code) .or. x_of(v) == 0 .or. type_of(v) == t_none) return
    x = role_of((x_of(v)), h)
    y = r_fixed
    if (y_of(v) > 0) y = role_of((y_of(v)), h)
    if ((x == r_linear .or. y == r_linear) .and. (x == r_linear .or. x == r_fixed) .and. (y == r_linear .or. y == r_fixed)) then
      call find_stride(v, x, y)
      if (role(v) /= r_other) return
    end if
    if (x == r_strided .and. y == r_fixed .or. x == r_fixed .and. y == r_strided) then
      if (type_bytes(type_of(v)) /= 8) return
      if (code == o_multiply .and. x == r_strided) then
        if (.not. is_constant(y_of(v))) return
        if (abs(n_of(y_of(v))) > 1000) return
        call set_strided(v, (step_of(x_of(v))), stride(x_of(v))*n_of(y_of(v)))
      else if (code == o_add) then
        if (x == r_strided) call set_strided(v, (step_of(x_of(v))), (stride(x_of(v))))
        if (y == r_strided) call set_strided(v, (step_of(y_of(v))), (stride(y_of(v))))
      end if
      return
    end if
    x = as_vector(x)
    y = as_vector(y)
    if (x /= r_vector .and. x /= r_fixed .and. x /= r_mask .or. y /= r_vector .and. y /= r_fixed .and. y /= r_mask) return
    if (code >= o_equal .and. code <= o_greater_equal) then
      if (x == r_mask .or. y == r_mask .or. x == r_fixed .and. y == r_fixed) return
      role(v) = r_mask
    else if (code == c_select .or. code == c_rare) then
      if (role_of((z_of(v)), h) /= r_mask) return
      if (x == r_mask .or. y == r_mask) then         ! a choice of truths, of which one can be known
        if (x /= r_mask .and. .not. is_known_truth((x_of(v))) .or. y /= r_mask .and. .not. is_known_truth((y_of(v)))) return
        if (code == c_select) role(v) = r_mask
        return
      end if
      role(v) = r_vector
    else if (x == r_mask .or. y == r_mask) then
      if (code /= o_and .and. code /= o_or .and. code /= o_xor) return
      if (x /= r_mask) return
      if (y /= r_mask) then                          ! .not. of a comparison
        if (code /= o_xor .or. .not. is_constant(y_of(v))) return
        if (n_of(y_of(v)) /= 1) return
      end if
      role(v) = r_mask
    else if (x == r_fixed .and. y == r_fixed) then
      if (is_known_operation(v)) role(v) = r_fixed
    else if (is_known_operation(v)) then
      role(v) = r_vector
    end if
  end subroutine find_role_of

  function is_known_truth(v) result(answer)          ! the constant 0 or 1
    integer, intent(in) :: v
    logical :: answer
    answer = is_constant(v)
    if (answer) answer = .not. type_is_real(type_of(v)) .and. (n_of(v) == 0 .or. n_of(v) == 1)
  end function is_known_truth

  ! A load that finds the address of each round in a lane, as in a table. Each lane has a load of its own, so the numbers have as
  ! many bytes as an address
  function is_gathered(v, h) result(answer)
    integer, intent(in) :: v, h
    logical :: answer
    answer = .false.
    if (code_of(v) /= o_load) return
    answer = role_of((x_of(v)), h) == r_vector .and. type_bytes(type_of(v)) == 8 .and. a_of(v) == 0 .and. z_of(v) == 0
  end function is_gathered

  subroutine find_role_of_call(v, h)                 ! there has to be a function for a whole register
    integer, intent(in) :: v, h
    integer :: k, r, vectors
    if (n_of(v) /= m_pure .or. .not. type_is_real(type_of(v))) return
    if (wide_form((a_of(v)), widest/type_bytes(type_of(v))) == 0 .or. y_of(v) > 2) return
    vectors = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (type_of(operand(k)) /= type_of(v)) return
      r = as_vector(role_of((operand(k)), h))
      if (r /= r_vector .and. r /= r_fixed) return
      if (r == r_vector) vectors = vectors + 1
    end do
    if (vectors > 0) role(v) = r_vector
  end subroutine find_role_of_call

  function as_vector(role) result(r)                 ! a linear value is also there in all lanes if an operation needs it so
    integer, intent(in) :: role
    integer :: r
    r = role
    if (role == r_linear) r = r_vector
  end function as_vector

  function minus_zero(type) result(bits)
    integer, intent(in) :: type
    integer(int64) :: bits
    bits = ishft(-1_int64, 63)
    if (type == t_f32) bits = 2147483648_int64
  end function minus_zero

  function is_known_operation(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: code
    code = code_of(v)
    if (type_is_real(type_of(v))) then
      answer = code == o_add .or. code == o_subtract .or. code == o_multiply .or. code == o_divide .or. code == o_square_root .or. &
               code == o_convert .or. code == o_negate .or. code == c_bits
    else
      answer = code == o_add .or. code == o_subtract .or. code == o_multiply .or. code == o_and .or. code == o_or .or. &
               code == o_xor .or. code == o_convert .or. code == o_negate .or. code == c_bits
      if (code == o_shift_left .or. code == o_shift_right) then
        if (.not. is_constant(y_of(v))) return
        answer = n_of(y_of(v)) > 0 .and. n_of(y_of(v)) < 8*type_bytes(type_of(v))
      end if
    end if
  end function is_known_operation

  subroutine find_stride(v, x, y)                    ! x and y: roles of the operands
    integer, intent(in) :: v, x, y
    integer(int64) :: first, second
    if (type_is_real(type_of(v)) .or. type_bytes(type_of(v)) < 4) return
    first = 0
    second = 0
    if (x == r_linear) first = stride(x_of(v))
    if (y == r_linear) second = stride(y_of(v))
    select case (code_of(v))
    case (o_add)
      stride(v) = first + second
    case (o_subtract)
      stride(v) = first - second
    case (o_multiply)
      if (.not. is_constant(y_of(v))) return
      if (abs(n_of(y_of(v))) > 1073741824_int64 .or. abs(first) > 1073741824_int64) return
      stride(v) = first*n_of(y_of(v))
    case (o_convert)
      if (type_is_real(a_of(v)) .or. type_bytes(a_of(v)) < 4) return
      if (type_bytes(type_of(v)) < type_bytes(a_of(v))) return
      stride(v) = first
    case default
      return
    end select
    role(v) = r_linear
  end subroutine find_stride

end module vector_loops
