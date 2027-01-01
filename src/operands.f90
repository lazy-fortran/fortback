! The operands of any operation: of most in x, y, z and the index of an address, of phis and calls in a list with z behind it.
! What only reads them lists them with one call. What changes them goes over the places, where 0 stands for none.
module operands
  use values, only: values_count, x_of, y_of, z_of, index_of, code_of, operand, has_list, first_of, next_of, end_value, grow, &
                    resolve, final_value, has_replaced
  use edges, only: sequence, reached_count
  implicit none
  private
  public :: list_operands, listed, listed_count, places_in, operand_at, put_operand, resolve_all, count_uses

  integer, allocatable :: listed(:)                  ! the operands of the last operation that somebody asked for
  integer :: listed_count

contains

  subroutine list_operands(v)
    integer, intent(in) :: v
    integer :: k, count
    if (.not. allocated(listed)) call grow(listed, 100)
    count = 0
    if (has_list(code_of(v))) then
      if (y_of(v) >= size(listed)) call grow(listed, y_of(v) + 1)
      do k = x_of(v), x_of(v) + y_of(v) - 1
        count = count + 1
        listed(count) = operand(k)
      end do
    else
      if (x_of(v) > 0) then
        count = 1
        listed(1) = x_of(v)
      end if
      if (y_of(v) > 0) then
        count = count + 1
        listed(count) = y_of(v)
      end if
      if (index_of(v) > 0) then
        count = count + 1
        listed(count) = index_of(v)
      end if
    end if
    if (z_of(v) > 0) then
      count = count + 1
      listed(count) = z_of(v)
    end if
    listed_count = count
  end subroutine list_operands

  function places_in(v) result(count)
    integer, intent(in) :: v
    integer :: count
    count = 4
    if (has_list(code_of(v))) count = y_of(v) + 1
  end function places_in

  function operand_at(v, k) result(x)
    integer, intent(in) :: v, k
    integer :: x
    if (has_list(code_of(v))) then
      x = z_of(v)
      if (k <= y_of(v)) x = operand(x_of(v) + k - 1)
      return
    end if
    select case (k)
    case (1)
      x = x_of(v)
    case (2)
      x = y_of(v)
    case (3)
      x = z_of(v)
    case default
      x = index_of(v)
    end select
  end function operand_at

  subroutine put_operand(v, k, x)
    integer, intent(in) :: v, k, x
    if (has_list(code_of(v))) then
      if (k <= y_of(v)) operand(x_of(v) + k - 1) = x
      if (k > y_of(v)) z_of(v) = x
      return
    end if
    select case (k)
    case (1)
      x_of(v) = x
    case (2)
      y_of(v) = x
    case (3)
      z_of(v) = x
    case default
      index_of(v) = x
    end select
  end subroutine put_operand

  subroutine resolve_all()                           ! no operand has a replacement any more
    integer :: i, v
    if (.not. has_replaced) return
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call resolve(v)
        v = next_of(v)
      end do
      end_value(sequence(i)) = final_value(end_value(sequence(i)))
    end do
    has_replaced = .false.
  end subroutine resolve_all

  subroutine count_uses(uses)                        ! of each value, by others and by the ends of blocks
    integer, allocatable, intent(inout) :: uses(:)
    integer :: i, v, k
    call grow(uses, values_count + 1)
    do i = 1, values_count
      uses(i) = 0
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call list_operands(v)
        do k = 1, listed_count
          uses(listed(k)) = uses(listed(k)) + 1
        end do
        v = next_of(v)
      end do
      v = end_value(sequence(i))
      if (v > 0) uses(v) = uses(v) + 1
    end do
  end subroutine count_uses

end module operands
