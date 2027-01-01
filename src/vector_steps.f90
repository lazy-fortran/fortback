! Loads and stores of a loop with several rounds at once whose places do not follow each other: a(2*i), the parts of complex
! numbers, a(n - i). See docs/optimiser.md.
module vector_steps
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: o_load, o_store, o_call, o_add, o_subtract, o_multiply, o_divide, o_square_root, o_negate, t_f64
  use values, only: code_of, type_of, x_of, y_of, n_of, fact_of, lanes_of, next_of, first_of, make_value, link_last, c_pair, &
                    c_lane, c_swap, c_rare, c_phi
  use processor, only: is_arm64
  use vector_loops, only: role_of, role, r_fixed, r_linear, r_vector, r_mask, r_sum, r_ordered, lane, is_gathered, &
                          is_spread, partner_of, known_step
  use vector_lanes, only: together
  implicit none
  private
  public :: place_in_round, has_steps, steps_pay, stays_together, keep_together, choose_order, round_of, load_steps, store_steps

  ! The lanes of all values are those of the rounds 0, 2, 1, 3, as they come out of two registers with every second number
  logical :: is_crossed
  ! Two rounds stand side by side as single operations, and bundles.f90 joins them to registers with two complex numbers
  logical :: stays_together
  integer :: place_in_round(4)                       ! the address of a load or store whose step is only known at run time
  !$omp threadprivate(is_crossed, stays_together, place_in_round)

contains

  function has_steps(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: v
    answer = .true.
    v = first_of(h)
    do while (v > 0)
      if (is_spread(v, h)) return
      v = next_of(v)
    end do
    answer = .false.
  end function has_steps

  ! Counts the instructions of as many rounds as the lanes do at once. They have to be clearly fewer, because on x86-64 only one or
  ! two units of a processor do shuffles. On Apple's all four do
  function steps_pay(h) result(answer)
    integer, intent(in) :: h
    logical :: answer
    integer :: v, at_once, one_by_one, part
    logical :: is_complex
    call choose_order(h)
    is_complex = is_arm64                            ! only complex numbers: one in a register needs no shuffles, see bundles.f90
    at_once = 0
    one_by_one = 0
    v = first_of(h)
    do while (v > 0)
      if (role(v) == r_vector .or. role(v) == r_mask) then
        part = 1
        if (is_spread(v, h)) part = instructions_of(v)
        if ((code_of(v) == o_load .or. code_of(v) == o_store) .and. partner_of(v) == 0) then
          if (.not. is_gathered(v, h)) is_complex = .false.
        end if
        if (code_of(v) == o_call .or. code_of(v) == o_divide .or. code_of(v) == o_square_root) then
          part = 4
          one_by_one = one_by_one + 3*together
        end if
        at_once = at_once + part
        one_by_one = one_by_one + together
      end if
      v = next_of(v)
    end do
    answer = .false.
    if (is_complex) return
    answer = 10*at_once <= 7*one_by_one .or. is_arm64 .and. 20*at_once <= 17*one_by_one
  end function steps_pay

  ! Loops with only complex numbers, on x86-64. Separate parts cost a shuffle for each load and store, parts side by side cost them
  ! for the products: with 1 for a shuffle or an operation of four lanes, a load or store of one part is cheaper by 1 and a product of
  ! two parts dearer by 1.5, or by 0.5 if one of them stays the same
  subroutine keep_together(h)
    integer, intent(in) :: h
    integer :: v, gain
    stays_together = .false.
    if (is_arm64 .or. together /= 4) return
    gain = 0
    v = first_of(h)
    do while (v > 0)
      select case (role_of(v, h))
      case (r_vector)
        if (code_of(v) == o_load .or. code_of(v) == o_store) then
          if (is_gathered(v, h)) then
            if (.not. has_neighbour(v, h)) return
          else
            if (partner_of(v) == 0) then             ! a real number for both parts: twice in a register, then two of these in one
              if (code_of(v) == o_store .or. type_of(v) /= t_f64 .or. is_spread(v, h)) return
              gain = gain - 4
            end if
            gain = gain + 2
          end if
        else if (type_of(v) == t_f64) then
          if (code_of(v) == o_multiply) then
            if (is_for_both(x_of(v), h, 3) .or. is_for_both(y_of(v), h, 3)) then
              v = next_of(v)                         ! no shuffle but that of the load
              cycle
            end if
            gain = gain - 3
            if (role_of(x_of(v), h) == r_fixed .or. role_of(y_of(v), h) == r_fixed) gain = gain + 2
          else if (code_of(v) /= o_add .and. code_of(v) /= o_subtract .and. code_of(v) /= o_negate) then
            return
          end if
        end if
      case (r_mask, r_sum, r_ordered)
        return
      end select
      v = next_of(v)
    end do
    stays_together = gain > 0
    if (stays_together) together = 2
  end subroutine keep_together

  recursive function is_for_both(v, h, depth) result(answer)     ! a real number from memory or a product of these
    integer, intent(in) :: v, h, depth
    logical :: answer
    answer = .false.
    if (depth == 0 .or. role_of(v, h) /= r_vector) return
    if (code_of(v) == o_load) answer = partner_of(v) == 0 .and. .not. is_gathered(v, h)
    if (code_of(v) /= o_multiply) return
    answer = is_for_both(x_of(v), h, depth - 1)
    if (answer) answer = is_for_both(y_of(v), h, depth - 1)
  end function is_for_both

  function has_neighbour(v, h) result(answer)        ! another load from a table, 8 bytes away
    integer, intent(in) :: v, h
    logical :: answer
    integer :: w
    answer = .true.
    w = first_of(h)
    do while (w > 0)
      if (is_gathered(w, h) .and. x_of(w) == x_of(v) .and. abs(n_of(w) - n_of(v)) == 8) return
      w = next_of(w)
    end do
    answer = .false.
  end function has_neighbour

  function instructions_of(v) result(count)
    integer, intent(in) :: v
    integer :: count
    integer(int64) :: step
    step = known_step(v)
    if (abs(step) == 8) then
      count = 2
      if (together == 4) count = 3
    else if (step == 16 .and. (code_of(v) == o_load .or. partner_of(v) > 0)) then
      count = 3
      if (partner_of(v) > 0) count = 2
      if (together == 4 .and. .not. is_crossed) count = count + 1
    else if (partner_of(v) > 0) then
      count = 2
      if (together == 4) count = 4
    else
      count = 3
      if (together == 4) count = 7
    end if
  end function instructions_of

  subroutine choose_order(h)
    integer, intent(in) :: h
    integer :: v
    logical :: has_pairs
    is_crossed = .false.
    if (together /= 4) return
    has_pairs = .false.
    v = first_of(h)
    do while (v > 0)
      if (role(v) == r_ordered) return
      if ((code_of(v) == o_load .or. code_of(v) == o_store) .and. role_of(v, h) == r_vector .and. .not. is_gathered(v, h)) then
        if (.not. is_spread(v, h)) return
        if (known_step(v) == -8) return
        if (known_step(v) == 16 .and. (code_of(v) == o_load .or. partner_of(v) > 0)) has_pairs = .true.
      end if
      v = next_of(v)
    end do
    is_crossed = has_pairs
  end subroutine choose_order

  function round_of(place) result(k)                 ! that the lane at this place belongs to, both from 0 on
    integer, intent(in) :: place
    integer :: k
    k = place
    if (is_crossed .and. (place == 1 .or. place == 2)) k = 3 - place
  end function round_of

  function lanes_made(b, code, x, y, n, lanes) result(w)       ! integers, too, are t_f64: only their bits count
    integer, intent(in) :: b, code, x, y, n, lanes
    integer :: w
    w = make_value(code, t_f64, x, y, int(n, int64))
    lanes_of(w) = lanes
    call link_last(b, w)
  end function lanes_made

  function in_order(x, b) result(w)                  ! exchanges the two lanes in the middle
    integer, intent(in) :: x, b
    integer :: w
    w = x
    if (together == 4 .and. .not. is_crossed) w = lanes_made(b, c_swap, x, 0, 2, 4)
  end function in_order

  function turned(x, b) result(w)                    ! the last lane first
    integer, intent(in) :: x, b
    integer :: w
    w = lanes_made(b, c_swap, x, 0, 0, together)
    if (together == 4) w = lanes_made(b, c_swap, w, 0, 1, 4)
  end function turned

  ! x: the address in the first of the rounds. other: the value of the load 8 bytes away that this one brings along, or 0
  subroutine load_steps(v, x, b, w, other)
    integer, intent(in) :: v, x, b
    integer, intent(out) :: w, other
    integer :: partner, low, high, first, second, k, half, upper, rows(4)
    integer(int64) :: step
    step = known_step(v)
    other = 0
    if (step == -8) then
      first = loaded(v, x, n_of(v) - 8*(together - 1), together, b)
      w = turned(first, b)
    else if (step == 16) then
      partner = partner_of(v)
      low = v
      if (partner > 0) then
        if (n_of(partner) < n_of(v)) low = partner
      end if
      first = loaded(v, x, (n_of(low)), together, b)
      second = loaded(v, x, n_of(low) + 8*together, together, b)
      w = lanes_made(b, c_pair, first, second, 1, together)
      w = in_order(w, b)
      if (partner == 0) return
      high = lanes_made(b, c_pair, first, second, 2, together)
      high = in_order(high, b)
      other = high
      if (low == v) return
      other = w
      w = high
    else if (partner_of(v) > 0) then                 ! both parts of each round, then the rounds 0 and 2 beside 1 and 3
      partner = partner_of(v)
      low = v
      if (n_of(partner) < n_of(v)) low = partner
      do k = 1, 4
        rows(k) = 0
      end do
      do k = 1, together
        rows(k) = loaded_in(round_of(k - 1), low, x, 2, b)
      end do
      first = rows(1)
      second = rows(2)
      if (together == 4) then
        first = lanes_made(b, c_pair, rows(1), rows(3), 0, 4)
        second = lanes_made(b, c_pair, rows(2), rows(4), 0, 4)
      end if
      w = lanes_made(b, c_pair, first, second, 1, together)
      other = lanes_made(b, c_pair, first, second, 2, together)
      if (low == v) return
      k = w
      w = other
      other = k
    else
      half = 0
      upper = 0
      do k = 0, together - 1, 2
        first = loaded_in(round_of(k), v, x, 0, b)
        second = loaded_in(round_of(k + 1), v, x, 0, b)
        upper = lanes_made(b, c_pair, first, second, 0, 2)
        if (k == 0) half = upper
      end do
      w = upper
      if (together == 4) w = lanes_made(b, c_pair, half, upper, 0, 4)
    end if
  end subroutine load_steps

  ! x: the address in the first of the rounds, place: that of the round k, without n further bytes
  subroutine go_to_round(k, v, x, place, n)
    integer, intent(in) :: k, v, x
    integer, intent(out) :: place
    integer(int64), intent(out) :: n
    place = x
    n = k*known_step(v)
    if (known_step(v) == 0) place = place_in_round(k + 1)
  end subroutine go_to_round

  function loaded_in(k, v, x, lanes, b) result(w)
    integer, intent(in) :: k, v, x, lanes, b
    integer :: w, place
    integer(int64) :: n
    call go_to_round(k, v, x, place, n)
    w = loaded(v, place, n_of(v) + n, lanes, b)
  end function loaded_in

  function loaded(v, x, n, lanes, b) result(w)
    integer, intent(in) :: v, x, lanes, b
    integer(int64), intent(in) :: n
    integer :: w
    w = make_value(o_load, t_f64, x, 0, n)
    lanes_of(w) = lanes
    fact_of(w) = fact_of(v)
    call link_last(b, w)
  end function loaded

  ! y: what v stores, with_partner: what the store 8 bytes away does, in all lanes
  subroutine store_steps(v, x, y, with_partner, b)
    integer, intent(in) :: v, x, y, with_partner, b
    integer :: partner, low, high, k, half, w
    integer(int64) :: step, n
    step = known_step(v)
    if (step == -8) then
      w = turned(y, b)
      call store_at(v, x, n_of(v) - 8*(together - 1), w, b)
      return
    end if
    partner = partner_of(v)
    if (partner > 0) then
      n = min(n_of(v), n_of(partner))
      low = y
      high = with_partner
      if (step == 16) then
        low = in_order(y, b)
        high = in_order(with_partner, b)
      end if
      if (n_of(partner) < n_of(v)) then
        w = low
        low = high
        high = w
      end if
      w = lanes_made(b, c_pair, low, high, 1, together)
      half = lanes_made(b, c_pair, low, high, 2, together)
      if (step /= 16) then
        do k = 0, together - 1                       ! in the order of the rounds
          low = w
          if (mod(round_of(k), 2) == 1) low = half
          if (together == 4) low = lanes_made(b, c_lane, low, 0, round_of(k)/2, 2)
          call store_in(k, v, x, min(n_of(v), n_of(partner)), low, b)
        end do
        return
      end if
      call store_at(v, x, n, w, b)
      call store_at(v, x, n + 8*together, half, b)
      return
    end if
    half = y
    do k = 0, together - 1
      if (together == 4 .and. mod(k, 2) == 0) half = lanes_made(b, c_lane, y, 0, k/2, 2)
      w = lanes_made(b, c_lane, half, 0, mod(k, 2), 0)
      call store_in(round_of(k), v, x, n_of(v), w, b)
    end do
  end subroutine store_steps

  subroutine store_in(k, v, x, first, y, b)          ! first: the distance in the first of the rounds
    integer, intent(in) :: k, v, x, y, b
    integer(int64), intent(in) :: first
    integer :: place
    integer(int64) :: n
    call go_to_round(k, v, x, place, n)
    call store_at(v, place, first + n, y, b)
  end subroutine store_in

  subroutine store_at(v, x, n, y, b)
    integer, intent(in) :: v, x, y, b
    integer(int64), intent(in) :: n
    integer :: w
    w = make_value(o_store, t_f64, x, y, n)
    lanes_of(w) = lanes_of(y)
    fact_of(w) = fact_of(v)
    call link_last(b, w)
  end subroutine store_at

end module vector_steps
