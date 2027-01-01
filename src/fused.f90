! A product that is only added or subtracted becomes one operation with the sum, if the processor has it: x*y + z with one rounding.
! It takes the time of the product alone.
module fused
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, t_f32, t_f64, o_constant, o_add, o_subtract, o_multiply, o_negate, o_fence, o_call, o_call_address
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, block_of, first_of, next_of, lanes_of, end_value, &
                    operand, operand_from, has_list, unlink, resolve, final_value, grow, c_fused, c_phi, c_splat, c_add_subtract, &
                    is_fused, is_rounded
  use edges, only: sequence, reached_count
  use processor, only: has_fma, rounds_products
  implicit none
  private
  public :: fuse_products

  integer, allocatable :: uses(:), sums(:)           ! of each product: all uses, and those that can take it in
  integer, allocatable :: depends(:)                 ! on a sum with this product
  !$omp threadprivate(uses, sums, depends)

contains

  subroutine fuse_products()
    integer :: i, k, v, next, x, y
    if (.not. has_fma) return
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
    if (answer .or. n_of(v) == is_fused .or. n_of(m) == is_rounded .or. rounds_products) return
    if (code_of(m) /= o_multiply .or. block_of(m) /= block_of(v) .or. lanes_of(m) /= lanes_of(v)) return
    if (x_of(v) == y_of(v) .or. (code_of(v) == c_add_subtract .and. m == y_of(v))) return
    w = x_of(v) + y_of(v) - m
    if (is_waiting_for(w, v)) return
    w = next_of(m)                                   ! the way of rounding can change between them
    do while (w /= v .and. w > 0)
      if (code_of(w) == o_fence .or. code_of(w) == o_call .or. code_of(w) == o_call_address) return
      w = next_of(w)
    end do
    answer = w == v
  end function fits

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
    integer :: signs
    signs = 0
    if (code_of(v) == o_subtract .and. is_second) signs = 1
    if (code_of(v) == o_subtract .and. .not. is_second) signs = 2
    if (code_of(v) == c_add_subtract) signs = 3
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
    integer :: minus
    minus = x
    if (lanes_of(minus) /= lanes_of(v)) return
    if (is_factor .and. n_of(v) > 1 .or. .not. is_factor .and. n_of(v) > 0) return
    if (code_of(minus) == o_negate) then
      x = x_of(minus)
    else if (code_of(minus) == o_subtract .and. is_minus_zero(x_of(minus))) then
      x = y_of(minus)
    else
      return
    end if
    n_of(v) = 1 - n_of(v)
    if (.not. is_factor) n_of(v) = 2
    uses(x) = uses(x) + 1
    uses(minus) = uses(minus) - 1
    if (uses(minus) > 0) return
    uses(x) = uses(x) - 1
    call unlink(minus)
  end subroutine take_sign

  function is_minus_zero(v) result(answer)           ! -0.0 - x is -x. With lanes this is how all of them change their sign
    integer, intent(in) :: v
    logical :: answer
    integer :: x
    answer = .false.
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
