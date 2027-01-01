! A product that is only added or subtracted becomes one operation with the sum, if the processor has it: x*y + z with one rounding.
! It takes the time of the product alone.
module fused
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, t_f32, t_f64, o_constant, o_add, o_subtract, o_multiply, o_negate, o_fence, o_call, o_call_address, &
                o_load
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, block_of, first_of, next_of, lanes_of, end_value, &
                    operand, operand_from, has_list, unlink, resolve, final_value, grow, c_fused, c_phi, c_splat, c_add_subtract, &
                    c_pair, c_swap, c_lane, c_by_lane, make_value, link_before, a_of, fact_of, has_effect, &
                    is_fused, is_rounded
  use edges, only: sequence, reached_count
  use processor, only: has_fma, rounds_products, is_arm64
  implicit none
  private
  public :: fuse_products, join_parts

  integer, allocatable :: uses(:), sums(:)           ! of each product: all uses, and those that can take it in
  integer, allocatable :: depends(:)                 ! on a sum with this product
  !$omp threadprivate(uses, sums, depends)

contains

  subroutine fuse_products()
    integer :: i, k, v, next, x, y
    if (.not. has_fma) return
    call turn_factors()
    call grow(uses, values_count + 1)
    call grow(sums, values_count + 1)
    call grow(depends, values_count + 1)
    do i = 1, values_count
      uses(i) = 0
      sums(i) = 0
      depends(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call resolve(v)
        if (has_list(code_of(v))) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            call count_one((operand(k)))
          end do
        else
          call count_one((x_of(v)))
          call count_one((y_of(v)))
        end if
        call count_one((z_of(v)))
        if (is_sum(v)) then
          x = x_of(v)
          y = y_of(v)
          if (fits(y, v)) then                       ! only one of two products goes into the sum
            sums(y) = sums(y) + 1
          else if (fits(x, v)) then
            sums(x) = sums(x) + 1
          end if
        end if
        v = next_of(v)
      end do
      end_value(sequence(i)) = final_value(end_value(sequence(i)))
      call count_one((end_value(sequence(i))))
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (is_sum(v)) then
          x = x_of(v)
          y = y_of(v)
          if (fits(y, v)) then
            if (sums(y) > 1 .and. uses(y) == sums(y)) call keep_if_sums_follow((y))
            if (uses(y) == sums(y) .or. n_of(y) == is_fused) call fuse(v, y, x, .true.)
          else if (fits(x, v)) then
            if (sums(x) > 1 .and. uses(x) == sums(x)) call keep_if_sums_follow((x))
            if (uses(x) == sums(x) .or. n_of(x) == is_fused) call fuse(v, x, y, .false.)
          end if
        end if
        v = next
      end do
    end do
  end subroutine fuse_products

  ! -(x*number) is x*(-number) if nothing else needs the product. Otherwise a sum could take that in, which then loses its rounding
  subroutine turn_factors()
    integer :: i, v, x, w, count
    integer(int64) :: sign
    count = 0
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (is_turned_number(v)) count = count + 1
        v = next_of(v)
      end do
    end do
    if (count == 0) return
    call count_uses()
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        if (is_turned_number(v)) then
          x = x_of(v)
          if (uses(x) == 1) then
            sign = ishft(1_int64, 63)
            if (type_of(v) == t_f32) sign = 2147483648_int64
            w = make_value(o_constant, (type_of(v)), 0, 0, ieor(n_of(y_of(x)), sign))
            call link_before(w, v)
            code_of(v) = o_multiply
            n_of(v) = n_of(x)
            x_of(v) = x_of(x)
            y_of(v) = w
            call unlink(x)
          end if
        end if
        v = next_of(v)
      end do
    end do
  end subroutine turn_factors

  function is_turned_number(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: x
    answer = .false.
    if (code_of(v) /= o_negate .or. .not. type_is_real(type_of(v)) .or. lanes_of(v) > 0) return
    x = final_value(x_of(v))
    x_of(v) = x
    if (code_of(x) /= o_multiply .or. n_of(x) == is_fused .or. block_of(x) /= block_of(v)) return
    answer = code_of(final_value(y_of(x))) == o_constant
    if (answer) y_of(x) = final_value(y_of(x))
  end function is_turned_number

  subroutine count_uses()
    integer :: i, k, v
    call grow(uses, values_count + 1)
    do i = 1, values_count
      uses(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call resolve(v)
        if (has_list(code_of(v))) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            call count_one((operand(k)))
          end do
        else
          call count_one((x_of(v)))
          call count_one((y_of(v)))
        end if
        call count_one((z_of(v)))
        v = next_of(v)
      end do
      call count_one(final_value(end_value(sequence(i))))
    end do
  end subroutine count_uses

  ! The complex product x*y with both parts of x in lanes of their own: x whole is enough for the instructions
  subroutine join_parts()
    integer :: i, v, next
    if (.not. is_arm64 .or. .not. has_fma) return
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (code_of(v) == c_fused .and. n_of(v) == 4) call join_parts_of(v)
        v = next
      end do
    end do
  end subroutine join_parts

  subroutine join_parts_of(v)
    integer, intent(in) :: v
    integer :: product, y, low, high, both, w
    product = z_of(v)
    high = number_of(x_of(v))
    if (high == 0) return
    if (code_of(high) == o_negate .and. lanes_of(high) == 0) then
      high = x_of(high)
      w = make_value(c_pair, t_f64, high, high, 0_int64)
      lanes_of(w) = 2
      call link_before(w, v)
      x_of(v) = w
      n_of(v) = 5
    end if
    if (code_of(product) /= o_multiply .or. lanes_of(product) /= 2) return
    y = y_of(product)
    low = number_of(x_of(product))
    if (low == 0) then
      y = x_of(product)
      low = number_of(y_of(product))
    end if
    if (low == 0) return
    both = whole_number(low, high)
    if (both == 0) return
    x_of(v) = both
    code_of(product) = c_by_lane
    n_of(product) = 0
    x_of(product) = y
    y_of(product) = both
  end subroutine join_parts_of

  function number_of(x) result(v)                    ! that stands in both lanes of x, 0: none
    integer, intent(in) :: x
    integer :: v
    v = 0
    if (lanes_of(x) /= 2) return
    if (code_of(x) == c_splat) v = x_of(x)
    if (code_of(x) /= c_pair .or. n_of(x) /= 0) return
    if (x_of(x) == y_of(x)) v = x_of(x)
  end function number_of

  function whole_number(low, high) result(both)      ! with these two lanes, 0: there is none
    integer, intent(in) :: low, high
    integer :: both, first, last, w
    both = 0
    if (code_of(low) == c_lane .and. code_of(high) == c_lane) then
      if (x_of(low) == x_of(high) .and. n_of(low) == 0 .and. n_of(high) == 1 .and. lanes_of(x_of(low)) == 2) both = x_of(low)
      return
    end if
    if (code_of(low) /= o_load .or. code_of(high) /= o_load .or. block_of(low) /= block_of(high)) return
    if (x_of(low) /= x_of(high) .or. n_of(high) /= n_of(low) + 8 .or. type_of(low) /= t_f64 .or. type_of(high) /= t_f64) return
    if (z_of(low) /= 0 .or. z_of(high) /= 0 .or. a_of(low) /= 0 .or. a_of(high) /= 0) return
    first = low
    last = high
    w = first
    do while (w > 0 .and. w /= last)
      if (has_effect(code_of(w))) return
      w = next_of(w)
    end do
    if (w == 0) then
      first = high
      last = low
      w = first
      do while (w > 0 .and. w /= last)
        if (has_effect(code_of(w))) return
        w = next_of(w)
      end do
      if (w == 0) return
    end if
    both = make_value(o_load, t_f64, (x_of(low)), 0, (n_of(low)))
    lanes_of(both) = 2
    fact_of(both) = fact_of(low)
    call link_before(both, first)
  end function whole_number

  ! One sum with the product m depends on another one, as in y = a + m, rest = (a - y) + m. Then the rest is that of a rounded product
  subroutine keep_if_sums_follow(m)
    integer, intent(in) :: m
    integer :: w, count
    count = 0
    w = next_of(m)
    do while (w > 0 .and. count < uses(m))
      if (is_sum(w)) then
        if (x_of(w) == m .or. y_of(w) == m) then
          count = count + 1
          if (follows((x_of(w)), m) .or. follows((y_of(w)), m)) then
            sums(m) = -1
            return
          end if
          depends(w) = m
        end if
      end if
      if (.not. has_list(code_of(w))) then
        if (follows((x_of(w)), m) .or. follows((y_of(w)), m) .or. follows((z_of(w)), m)) depends(w) = m
      end if
      w = next_of(w)
    end do
  end subroutine keep_if_sums_follow

  function follows(w, m) result(answer)
    integer, intent(in) :: w, m
    logical :: answer
    answer = .false.
    if (w > 0) answer = depends(w) == m .and. block_of(w) == block_of(m)
  end function follows

  subroutine count_one(v)
    integer, intent(in) :: v
    if (v > 0) uses(v) = uses(v) + 1
  end subroutine count_one

  function is_sum(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = (code_of(v) == o_add .or. code_of(v) == o_subtract .or. code_of(v) == c_add_subtract) .and. type_is_real(type_of(v))
  end function is_sum

  function fits(m, v) result(answer)                 ! is m a product that the sum v can take in?
    integer, intent(in) :: m, v
    logical :: answer
    integer :: w
    answer = code_of(m) == o_multiply .and. n_of(m) == is_fused .and. n_of(v) == is_fused
    if (answer .or. n_of(v) == is_fused) return
    if ((n_of(m) == is_rounded .or. rounds_products) .and. .not. is_zero(x_of(v) + y_of(v) - m)) return
    if (code_of(m) /= o_multiply .or. block_of(m) /= block_of(v) .or. lanes_of(m) /= lanes_of(v)) return
    if (x_of(v) == y_of(v)) return
    if (code_of(v) == c_add_subtract .and. m == y_of(v)) then
      if (.not. is_turned_product(m)) return
    end if
    w = x_of(v) + y_of(v) - m
    if (is_waiting_for(w, v)) return
    w = next_of(m)                                   ! the way of rounding can change between them
    do while (w /= v .and. w > 0)
      if (code_of(w) == o_fence .or. code_of(w) == o_call .or. code_of(w) == o_call_address) return
      w = next_of(w)
    end do
    answer = w == v
  end function fits

  function is_zero(x) result(answer)                 ! 0 + x*y only changes the sign of a zero, also with one rounding
    integer, intent(in) :: x
    logical :: answer
    answer = .false.
    if (x > 0) answer = code_of(x) == o_constant .and. n_of(x) == 0
  end function is_zero

  ! The same number in both lanes times exchanged ones: the second part of a complex product, for which ARM64 has an instruction
  function is_turned_product(m) result(answer)
    integer, intent(in) :: m
    logical :: answer
    integer :: x, y
    answer = .false.
    if (.not. is_arm64 .or. type_of(m) /= t_f64) return
    call find_factors(m, x, y)
    answer = x > 0
  end function is_turned_product

  subroutine find_factors(m, x, y)                   ! of such a product, y before the exchange. x = 0: it is none
    integer, intent(in) :: m
    integer, intent(out) :: x, y
    integer :: i
    do i = 1, 2
      x = x_of(m)
      y = y_of(m)
      if (i == 2) x = y
      if (i == 2) y = x_of(m)
      if (code_of(y) /= c_swap .or. lanes_of(y) /= 2) cycle
      y = x_of(y)
      if (code_of(x) == c_splat) return
      if (code_of(x) == c_pair) then
        if (x_of(x) == y_of(x) .and. n_of(x) == 0) return
      end if
    end do
    x = 0
  end subroutine find_factors

  ! In a short loop that adds up products, each round waits for the sum of the last one, and a sum alone is there a cycle earlier
  function is_waiting_for(z, v) result(answer)
    integer, intent(in) :: z, v
    logical :: answer
    integer :: w, k, count
    answer = .false.
    if (code_of(z) /= c_phi .or. block_of(z) /= block_of(v)) return
    do k = x_of(z), x_of(z) + y_of(z) - 1
      if (final_value(operand(k)) == v) answer = .true.
    end do
    count = 0
    w = first_of(block_of(v))
    do while (w > 0)
      count = count + 1
      w = next_of(w)
    end do
    if (count > 20) answer = .false.
  end function is_waiting_for

  subroutine fuse(v, m, other, is_second)
    integer, intent(in) :: v, m, other
    logical, intent(in) :: is_second                 ! m is the second operand
    integer :: signs, x, y
    signs = 0
    if (code_of(v) == o_subtract .and. is_second) signs = 1
    if (code_of(v) == o_subtract .and. .not. is_second) signs = 2
    if (code_of(v) == c_add_subtract) signs = 3
    if (signs == 3 .and. is_second) signs = 4
    if (signs < 2 .and. is_minus_one(y_of(m))) then  ! the product is exact, and a difference is there a cycle earlier
      code_of(v) = o_subtract
      if (signs == 1) code_of(v) = o_add
      x_of(v) = other
      y_of(v) = x_of(m)
      n_of(v) = 0
      uses(x_of(m)) = uses(x_of(m)) + 1
      call leave_product(m)
      return
    end if
    code_of(v) = c_fused
    n_of(v) = signs
    z_of(v) = other
    x_of(v) = x_of(m)
    y_of(v) = y_of(m)
    if (signs == 4) then
      call find_factors(m, x, y)
      x_of(v) = x
      y_of(v) = y
      uses(y) = uses(y) + 1
    end if
    uses(x_of(m)) = uses(x_of(m)) + 1
    uses(y_of(m)) = uses(y_of(m)) + 1
    call leave_product(m)
    call take_sign(v, x_of(v), .true.)
    call take_sign(v, y_of(v), .true.)
    call take_sign(v, z_of(v), .false.)
  end subroutine fuse

  subroutine leave_product(m)                        ! one sum does without it, maybe the last one
    integer, intent(in) :: m
    uses(m) = uses(m) - 1
    sums(m) = sums(m) - 1
    if (uses(m) > 0) return
    uses(x_of(m)) = uses(x_of(m)) - 1
    uses(y_of(m)) = uses(y_of(m)) - 1
    call unlink(m)
  end subroutine leave_product

  subroutine take_sign(v, x, is_factor)              ! of the operand x, which can be minus another value
    integer, intent(in) :: v
    integer, intent(inout) :: x
    logical, intent(in) :: is_factor
    integer :: minus, signs
    minus = x
    if (lanes_of(minus) /= lanes_of(v)) return
    if (n_of(v) >= 3 .and. n_of(v) <= 5) return
    signs = turned(int(n_of(v)), is_factor)
    if (signs == 6 .and. is_arm64 .and. lanes_of(v) > 0) return
    if (code_of(minus) == o_negate) then
      x = x_of(minus)
    else if (code_of(minus) == o_subtract .and. is_minus_zero(x_of(minus))) then
      x = y_of(minus)
    else
      return
    end if
    n_of(v) = signs
    uses(x) = uses(x) + 1
    uses(minus) = uses(minus) - 1
    if (uses(minus) > 0) return
    uses(x) = uses(x) - 1
    call unlink(minus)
  end subroutine take_sign

  function turned(signs, is_factor) result(new)      ! n of c_fused with the other sign of the product or of the number z
    integer, intent(in) :: signs
    logical, intent(in) :: is_factor
    integer :: new
    new = 0
    if (signs == 0 .and. is_factor .or. signs == 6 .and. .not. is_factor) new = 1
    if (signs == 0 .and. .not. is_factor .or. signs == 6 .and. is_factor) new = 2
    if (signs == 1 .and. .not. is_factor .or. signs == 2 .and. is_factor) new = 6
  end function turned

  function is_minus_zero(v) result(answer)           ! -0.0 - x is -x. With lanes this is how all of them change their sign
    integer, intent(in) :: v
    logical :: answer
    integer :: x
    answer = .false.
    if (v == 0) return                               ! an operation without operands
    x = v
    if (code_of(x) == c_splat) x = x_of(x)
    if (code_of(x) /= o_constant) return
    if (type_of(x) == t_f64) answer = n_of(x) == ishft(-1_int64, 63)
    if (type_of(x) == t_f32) answer = n_of(x) == 2147483648_int64
  end function is_minus_zero

  function is_minus_one(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (code_of(v) /= o_constant .or. lanes_of(v) > 0) return
    if (type_of(v) == t_f64) answer = n_of(v) == ishft(3071_int64, 52)
    if (type_of(v) == t_f32) answer = n_of(v) == 3212836864_int64
  end function is_minus_one

end module fused
