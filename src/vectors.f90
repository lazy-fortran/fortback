! Loops whose rounds do not depend on each other do several rounds at once, see docs/optimiser.md.
!
! A loop of one block that counts its rounds down gets a second one in front of it, which handles as many elements at once as fit
! into 32 bytes. What is left goes through the loop as it was. Each number gets as few bytes as it needs: often the range of the
! operands shows that 16 or 32 bits are enough, although the program calculates with 64.
module vectors
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, t_i32, o_constant, o_add, o_subtract, o_negate, o_and, o_or, o_xor, o_equal, o_not_equal, &
      o_greater_equal
  use values, only: values_count, unlink, end_kind, to_1, to_2, wide_name, e_branch, code_of, type_of, x_of, y_of, z_of, a_of, &
                    n_of, block_of, first_of, next_of, make_value, link_before, is_constant, c_select, c_rare, c_phi
  use edges, only: sequence, reached_count, loop_head
  use loops, only: front_of
  use value_facts, only: is_truth_within
  use flat_loops, only: flatten, put_branches_back
  use processor, only: is_arm64, has_free_sums
  use vector_loops, only: widest, r_fixed, are_counted, rest, limit, find_counter, open_counts, role_of, find_roles, is_worth_it, &
                          from_round, uses, most_terms, needs_last, needs_sums
  use vector_lanes, only: choose_lanes
  use vector_places, only: find_dependences
  use vector_steps, only: has_steps, steps_pay, keep_together, stays_together
  use vector_code, only: build
  implicit none
  private
  public :: make_vectors

contains

  subroutine make_vectors(is_changed)                ! fronts of loops are known
    logical, intent(out) :: is_changed
    integer :: i, h, count, v, before, last
    logical :: fits, is_flat
    is_changed = .false.
    if (wide_name == 0) return
    widest = 32
    if (is_arm64) widest = 16
    are_counted = .false.
    count = reached_count
    do i = 1, count
      h = sequence(i)
      if (loop_head(h) /= h) cycle
      if (front_of(h) == 0) cycle
      is_flat = .false.
      if (end_kind(h) /= e_branch .or. to_1(h) /= h .and. to_2(h) /= h) then
        call flatten(h, is_flat)
        if (.not. is_flat) cycle
        are_counted = .false.                        ! the choices are new
      end if
      call join_terms(h)
      before = values_count
      call compare_choices(h)
      last = values_count
      call find_counter(h, h, fits)
      if (fits) call judge(h, fits)
      if (fits) then
        if (is_flat .and. needs_sums) needs_last = .true.        ! put_branches_back knows only the exit that was there
        call build(h)
        is_changed = .true.
      end if
      if (.not. is_flat) cycle
      do v = before + 1, last                        ! a choice that they stand in front of can become a phi again
        call unlink(v)
      end do
      call put_branches_back()
      are_counted = .false.
    end do
  end subroutine make_vectors

  ! s + a - b becomes s + (a + (-b)) for a sum s over the rounds, if its terms can be added in any order
  subroutine join_terms(h)
    integer, intent(in) :: h
    integer :: v, next, x, k, first, second
    if (.not. has_free_sums) return
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) /= c_phi) return
      if (type_is_real(type_of(v)) .and. y_of(v) == 2) then
        do k = 1, most_terms
          if (.not. are_counted) call open_counts()
          next = from_round(v, h)
          if (next == 0) exit
          if (.not. is_free_sum(next, h) .or. uses(v) /= 1) exit
          call add_negative(next)
          if (x_of(next) == v .or. y_of(next) == v) exit
          x = x_of(next)
          if (.not. is_free_sum(x, h)) exit
          if (uses(x) /= 1) exit
          call add_negative(x)
          first = x_of(x)                            ! (first + second) + third
          second = y_of(x)
          if (second == v) then
            first = v
            second = x_of(x)
          end if
          if (first /= v .and. .not. is_free_sum(first, h)) exit
          call unlink(x)
          call link_before(x, next)
          x_of(x) = second
          y_of(x) = y_of(next)
          x_of(next) = first
          y_of(next) = x
          are_counted = .false.
        end do
      end if
      v = next_of(v)
    end do
  end subroutine join_terms

  function is_free_sum(v, h) result(answer)
    integer, intent(in) :: v, h
    logical :: answer
    answer = (code_of(v) == o_add .or. code_of(v) == o_subtract) .and. n_of(v) == 1 .and. block_of(v) == h
    if (answer) answer = type_is_real(type_of(v))
  end function is_free_sum

  subroutine add_negative(v)
    integer, intent(in) :: v
    integer :: w
    if (code_of(v) /= o_subtract) return
    w = make_value(o_negate, (type_of(v)), (y_of(v)), 0, 0_int64)
    call link_before(w, v)
    code_of(v) = o_add
    y_of(v) = w
    are_counted = .false.
  end subroutine add_negative

  ! A choice by a whole number, such as a bit, gets a comparison with 0, whose lanes the choice can take. Two truths that are not
  ! equal are an exclusive or
  subroutine compare_choices(h)
    integer, intent(in) :: h
    integer :: v, w, zero, one
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_not_equal .or. code_of(v) == o_equal) then
        if (.not. (is_constant(x_of(v)) .or. is_constant(y_of(v)))) then
          if (is_truth_within((x_of(v)), 4) .and. is_truth_within((y_of(v)), 4)) then
            if (code_of(v) == o_equal) then
              one = make_value(o_constant, t_i32, 0, 0, 1_int64)
              call link_before(one, v)
              w = make_value(o_xor, t_i32, (x_of(v)), (y_of(v)), 0_int64)
              call link_before(w, v)
              x_of(v) = w
              y_of(v) = one
            end if
            code_of(v) = o_xor
            a_of(v) = 0
            are_counted = .false.
          end if
        end if
      end if
      if (code_of(v) == c_select .or. code_of(v) == c_rare) then
        if (.not. is_question(z_of(v), 4)) then
          zero = make_value(o_constant, (type_of(z_of(v))), 0, 0, 0_int64)
          call link_before(zero, v)
          w = make_value(o_not_equal, t_i32, (z_of(v)), zero, 0_int64)
          a_of(w) = type_of(z_of(v))
          call link_before(w, v)
          z_of(v) = w
          are_counted = .false.
        end if
      end if
      v = next_of(v)
    end do
  end subroutine compare_choices

  recursive function is_question(v, depth) result(answer)      ! the result of comparisons
    integer, intent(in) :: v, depth
    logical :: answer
    integer :: code
    code = code_of(v)
    answer = code >= o_equal .and. code <= o_greater_equal .or. is_constant(v) .or. depth == 0
    if (code == c_select) answer = is_truth_within(v, depth)
    if (answer .or. code /= o_and .and. code /= o_or .and. code /= o_xor) return
    answer = is_question((x_of(v)), depth - 1)
    if (answer) answer = is_question((y_of(v)), depth - 1)
  end function is_question

  subroutine judge(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    if (.not. are_counted) call open_counts()
    call find_roles(h, fits)
    if (fits .and. rest == 0) fits = role_of(limit, h) == r_fixed
    if (fits) fits = is_worth_it(h)
    if (fits) call choose_lanes(h, fits)
    if (fits) then
      call keep_together(h)
      if (has_steps(h) .and. .not. stays_together) fits = steps_pay(h)
    end if
    if (fits) call find_dependences(h, fits)
  end subroutine judge

end module vectors
