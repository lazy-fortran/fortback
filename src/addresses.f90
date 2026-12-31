! The address of a load or store in a loop is a sum: what stays the same in the loop is added up in front of it, so that only
! something like base + index*8 is left inside, which the processor calculates within the load.
!
! The sum is taken apart into terms factor*value*scale. A term that is known in front of the loop moves there, and the same happens
! again for the loop around it. Constants go into the distance of the load or store, so that a(i - 1) and a(i + 1) share all sums.
!
! A sum of numbers with 32 bits that is widened for an address becomes a sum of wide numbers. No program may let it leave its range.
module addresses
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_i32, t_i64, t_u64, o_constant, o_load, o_store, o_add, o_subtract, o_multiply, &
                o_shift_left, o_negate, o_convert
  use values, only: code_of, type_of, x_of, y_of, a_of, n_of, first_of, next_of, make_value, link_last, link_before, &
                    is_constant, resolve, final_value, c_phi
  use edges, only: sequence, reached_count, loop_head
  use loops, only: front_of, is_outside
  implicit none
  private
  public :: add_addresses_in_front

  integer, parameter :: most = 200                   ! terms of a sum and of those in front of the loops around it
  integer, parameter :: most_known = 40
  integer(int64), parameter :: large = 1073741824    ! factors and distances stay below it
  integer :: terms
  integer :: value(most), scale(most)                ! scale: a value or 0
  integer :: narrow(most)                            ! 1: a number with 32 bits, to be widened
  integer(int64) :: factor(most)
  integer(int64) :: distance                         ! the sum of all constants
  logical :: fits
  integer :: known, known_from(most_known), known_to(most_known)         ! addresses that this block has already
  integer(int64) :: known_distance(most_known)
  !$omp threadprivate(terms, value, scale, narrow, factor, distance, fits, known, known_from, known_to, known_distance)

contains

  subroutine add_addresses_in_front()                ! fronts of loops are known
    integer :: i, b, v, next
    do i = 1, reached_count
      b = sequence(i)
      if (loop_head(b) == 0) cycle
      if (front_of((loop_head(b))) == 0) cycle
      known = 0
      v = first_of(b)
      do while (v > 0)
        next = next_of(v)
        if (code_of(v) == o_load .or. code_of(v) == o_store) then
          call resolve(v)
          if (type_bytes((type_of(x_of(v)))) == 8) call improve(v, b)
        end if
        v = next
      end do
    end do
  end subroutine add_addresses_in_front

  subroutine improve(v, b)                           ! load or store v
    integer, intent(in) :: v, b
    integer :: x, w, k
    x = x_of(v)
    if (code_of(x) /= o_add .and. code_of(x) /= o_subtract) return
    if (is_outside(x, (loop_head(b)))) return
    w = 0
    do k = 1, known
      if (known_from(k) == x) then
        w = known_to(k)
        distance = known_distance(k)
      end if
    end do
    if (w == 0) then
      fits = .true.
      distance = 0
      terms = 1
      value(1) = x
      scale(1) = 0
      narrow(1) = 0
      factor(1) = 1
      call try_sum(b)
      if (.not. fits) return
      terms = 1
      value(1) = x
      scale(1) = 0
      narrow(1) = 0
      factor(1) = 1
      distance = 0
      w = sum_in(1, 1, b, v)
      if (known < most_known) known = known + 1
      known_from(known) = x
      known_to(known) = w
      known_distance(known) = distance
    end if
    if (abs(n_of(v) + distance) >= large) then
      w = made(o_add, w, constant(distance, b, v), b, v)
      type_of(w) = t_u64
    else
      n_of(v) = n_of(v) + distance
    end if
    x_of(v) = w
  end subroutine improve

  subroutine try_sum(b)                              ! are there few enough terms? Makes nothing
    integer, intent(in) :: b
    integer :: h, first, last, k, place
    place = b
    first = 1
    last = 1
    do while (place > 0)
      h = loop_head(place)
      if (h == 0) return
      if (front_of(h) == 0) return
      do k = first, last
        call collect((value(k)), (factor(k)), (scale(k)), (narrow(k)), h, last + 1, 1)
        if (.not. fits) return
      end do
      first = last + 1
      last = terms
      place = front_of(h)
    end do
  end subroutine try_sum

  ! The terms first to last, added up in block b in front of the operation before, 0: at its end
  recursive function sum_in(first, last, b, before) result(w)
    integer, intent(in) :: first, last, b, before
    integer :: w
    integer :: h, k, start, end_of_terms, same, all_same, other, now
    integer(int64) :: common
    logical :: is_inside
    h = loop_head(b)
    if (h > 0) then
      if (front_of(h) == 0) h = 0
    end if
    start = first
    end_of_terms = last
    if (h > 0) then
      start = terms + 1
      do k = first, last
        call collect((value(k)), (factor(k)), (scale(k)), (narrow(k)), h, start, 1)
      end do
      end_of_terms = terms
    end if
    w = 0
    same = start                                     ! the terms start to same - 1 are known in front
    if (h > 0) then
      do k = start, end_of_terms
        if (is_known_in_front(k, h)) then
          call exchange(k, same)
          same = same + 1
        end if
      end do
      if (same > start) w = sum_in(start, same - 1, (front_of(h)), 0)
    end if
    if (same > end_of_terms) then
      if (w == 0) w = constant(0_int64, b, before)
      return
    end if
    call sort_terms(same, end_of_terms)
    common = factor(same)                            ! (i + j)*8 is one index, i*8 + j*8 is none
    all_same = 1
    do k = same, end_of_terms
      if (factor(k) /= common .or. scale(k) /= 0) all_same = 0
    end do
    is_inside = h > 0 .and. all_same == 1 .and. end_of_terms > same .and. common /= 1
    now = w
    if (is_inside) now = 0
    do k = same, end_of_terms                        ! what is added comes before what is subtracted
      if (factor(k) < 0 .and. .not. is_inside) cycle
      other = value_of(k, b, before)
      if (.not. is_inside) other = product_of(k, (factor(k)), b, before)
      now = added(now, other, b, before)
    end do
    do k = same, end_of_terms
      if (factor(k) >= 0 .or. is_inside) cycle
      other = product_of(k, -factor(k), b, before)
      if (now == 0) now = constant(0_int64, b, before)
      now = made(o_subtract, now, other, b, before)
    end do
    if (is_inside) then
      now = made(o_multiply, now, constant(common, b, before), b, before)
      now = added(w, now, b, before)
    end if
    w = now
  end function sum_in

  function is_known_in_front(k, h) result(answer)    ! both factors of the term. The second one can stand in a loop around the first
    integer, intent(in) :: k, h
    logical :: answer
    answer = is_outside((value(k)), h)
    if (answer .and. scale(k) > 0) answer = is_outside((scale(k)), h)
  end function is_known_in_front

  function value_of(k, b, before) result(w)          ! of a term, with 64 bits
    integer, intent(in) :: k, b, before
    integer :: w
    w = value(k)
    if (narrow(k) == 0) return
    w = make_value(o_convert, t_i64, w, 0, 0_int64)
    a_of(w) = t_i32
    call link(w, b, before)
  end function value_of

  function added(x, y, b, before) result(w)          ! x = 0: nothing yet
    integer, intent(in) :: x, y, b, before
    integer :: w
    w = y
    if (x > 0) w = made(o_add, x, y, b, before)
  end function added

  function product_of(k, c, b, before) result(w)
    integer, intent(in) :: k, b, before
    integer(int64), intent(in) :: c
    integer :: w
    w = value_of(k, b, before)
    if (scale(k) > 0) w = made(o_multiply, w, (scale(k)), b, before)
    if (c /= 1) w = made(o_multiply, w, constant(c, b, before), b, before)
  end function product_of

  function made(code, x, y, b, before) result(w)
    integer, intent(in) :: code, x, y, b, before
    integer :: w
    w = make_value(code, t_i64, x, y, 0_int64)
    if (code /= o_multiply) type_of(w) = t_u64
    call link(w, b, before)
  end function made

  function constant(n, b, before) result(w)
    integer(int64), intent(in) :: n
    integer, intent(in) :: b, before
    integer :: w
    w = make_value(o_constant, t_i64, 0, 0, n)
    call link(w, b, before)
  end function constant

  subroutine link(w, b, before)
    integer, intent(in) :: w, b, before
    if (before > 0) then
      call link_before(w, before)
    else
      call link_last(b, w)
    end if
  end subroutine link

  ! Adds v*c*s to the terms from first on, as far taken apart as its operations stand in the loop h
  recursive subroutine collect(v, c, s, is_narrow, h, first, depth)
    integer, intent(in) :: v, s, is_narrow, h, first, depth
    integer(int64), intent(in) :: c
    integer :: w, code, x, y
    integer(int64) :: n
    w = final_value(v)
    if (.not. fits .or. c == 0) return
    if (abs(c) >= large .or. depth > 30) then
      fits = .false.
      return
    end if
    if (is_constant(w)) then
      if (abs(n_of(w)) >= large) then
        fits = .false.
      else if (s > 0) then
        call add_term(s, c*n_of(w), 0, 0, first)
      else
        distance = distance + c*n_of(w)
        if (abs(distance) >= large*large) fits = .false.
      end if
      return
    end if
    code = code_of(w)
    if (is_outside(w, h) .and. (code == o_add .or. code == o_subtract) .and. type_bytes(type_of(w)) == 8 - 4*is_narrow) then
      y = final_value((y_of(w)))                     ! only the constant leaves a sum that stands in front already
      if (is_constant(y)) then
        n = c
        if (code == o_subtract) n = -c
        call collect((x_of(w)), c, s, is_narrow, h, first, depth + 1)
        call collect(y, n, s, is_narrow, h, first, depth + 1)
        return
      end if
    end if
    if (code /= o_add .and. code /= o_subtract .and. code /= o_negate .and. code /= o_convert .and. code /= o_shift_left .and. &
        code /= o_multiply .or. is_outside(w, h) .or. type_is_real(type_of(w)) .or. &
        type_bytes(type_of(w)) /= 8 - 4*is_narrow) then
      call add_term(w, c, s, is_narrow, first)
      return
    end if
    if (is_narrow == 1) then
      if (.not. is_worth_it(w, h)) then
        call add_term(w, c, s, is_narrow, first)
        return
      end if
    end if
    x = final_value((x_of(w)))
    y = 0
    if (code /= o_negate .and. code /= o_convert) y = final_value((y_of(w)))
    if (code == o_add) then
      call collect(x, c, s, is_narrow, h, first, depth + 1)
      call collect(y, c, s, is_narrow, h, first, depth + 1)
    else if (code == o_subtract) then
      call collect(x, c, s, is_narrow, h, first, depth + 1)
      call collect(y, -c, s, is_narrow, h, first, depth + 1)
    else if (code == o_negate) then
      call collect(x, -c, s, is_narrow, h, first, depth + 1)
    else if (code == o_convert) then
      if (is_same_long(w)) then
        call collect(x, c, s, is_narrow, h, first, depth + 1)
      else if (a_of(w) == t_i32 .and. is_narrow == 0) then
        call collect(x, c, s, 1, h, first, depth + 1)
      else
        call add_term(w, c, s, is_narrow, first)
      end if
    else if (code == o_shift_left .and. is_small_shift(y)) then
      n = ishft(1_int64, int(n_of(y)))
      call collect(x, c*n, s, is_narrow, h, first, depth + 1)
    else if (code == o_multiply .and. is_constant(y)) then
      n = n_of(y)
      if (abs(n) >= large) then
        call add_term(w, c, s, is_narrow, first)
      else
        call collect(x, c*n, s, is_narrow, h, first, depth + 1)
      end if
    else if (code == o_multiply .and. s == 0 .and. is_narrow == 0 .and. is_outside(y, h)) then
      call collect(x, c, y, 0, h, first, depth + 1)
    else if (code == o_multiply .and. s == 0 .and. is_narrow == 0 .and. is_outside(x, h)) then
      call collect(y, c, x, 0, h, first, depth + 1)
    else
      call add_term(w, c, s, is_narrow, first)
    end if
  end subroutine collect

  ! Two parts of a narrow sum that both change in the loop stay together, as each one alone needs its own product. Counters do not
  function is_worth_it(w, h) result(answer)
    integer, intent(in) :: w, h
    logical :: answer
    answer = .true.
    if (code_of(w) == o_add .or. code_of(w) == o_subtract) answer = changing_parts(w, h, 1) < 2 .or. &
        is_constant(final_value((y_of(w))))
  end function is_worth_it

  recursive function changing_parts(v, h, depth) result(count)
    integer, intent(in) :: v, h, depth
    integer :: count, w
    w = final_value(v)
    count = 0
    if (is_constant(w) .or. is_outside(w, h) .or. code_of(w) == c_phi) return
    count = 1
    if (code_of(w) /= o_add .and. code_of(w) /= o_subtract) return
    if (depth > 10) return
    count = changing_parts((x_of(w)), h, depth + 1) + changing_parts((y_of(w)), h, depth + 1)
  end function changing_parts

  function is_same_long(w) result(answer)            ! a conversion that changes no bit
    integer, intent(in) :: w
    logical :: answer
    answer = a_of(w) == t_i64 .or. a_of(w) == t_u64
  end function is_same_long

  function is_small_shift(y) result(answer)
    integer, intent(in) :: y
    logical :: answer
    answer = is_constant(y)
    if (answer) answer = n_of(y) >= 0 .and. n_of(y) < 30
  end function is_small_shift

  subroutine add_term(v, c, s, is_narrow, first)
    integer, intent(in) :: v, s, is_narrow, first
    integer(int64), intent(in) :: c
    integer :: k
    do k = first, terms
      if (value(k) == v .and. scale(k) == s .and. narrow(k) == is_narrow) then
        factor(k) = factor(k) + c
        if (factor(k) == 0) then
          call exchange(k, terms)
          terms = terms - 1
        end if
        return
      end if
    end do
    if (terms == most) then
      fits = .false.
      return
    end if
    terms = terms + 1
    value(terms) = v
    scale(terms) = s
    narrow(terms) = is_narrow
    factor(terms) = c
  end subroutine add_term

  subroutine exchange(i, k)
    integer, intent(in) :: i, k
    integer :: n
    integer(int64) :: c
    n = value(i)
    value(i) = value(k)
    value(k) = n
    n = scale(i)
    scale(i) = scale(k)
    scale(k) = n
    n = narrow(i)
    narrow(i) = narrow(k)
    narrow(k) = n
    c = factor(i)
    factor(i) = factor(k)
    factor(k) = c
  end subroutine exchange

  ! The same order for the same terms, so that equal sums are found. Addresses come first
  subroutine sort_terms(first, last)
    integer, intent(in) :: first, last
    integer :: i, k
    do i = first + 1, last
      k = i
      do while (k > first)
        if (.not. comes_before(k, k - 1)) exit
        call exchange(k, k - 1)
        k = k - 1
      end do
    end do
  end subroutine sort_terms

  function comes_before(i, k) result(answer)
    integer, intent(in) :: i, k
    logical :: answer
    logical :: is_address, is_other
    is_address = is_base(i)
    is_other = is_base(k)
    if (is_address .and. .not. is_other) then
      answer = .true.
    else if (is_other .and. .not. is_address) then
      answer = .false.
    else if (value(i) /= value(k)) then
      answer = value(i) < value(k)
    else
      answer = scale(i) < scale(k)
    end if
  end function comes_before

  function is_base(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    answer = type_of(value(k)) == t_u64 .and. factor(k) == 1 .and. scale(k) == 0
  end function is_base

end module addresses
