! An access of ARM64 has either an index or a distance. In a loop, base + index*8 + distance therefore becomes an access to
! (base + distance) + index*8 with the first sum in front of the loop, as long as there are registers for these sums.
module arm64_addresses
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: t_i64, t_u64, o_constant, o_add, o_load, o_store
  use values, only: code_of, type_of, x_of, n_of, index_of, first_of, next_of, make_value, link_last, resolve
  use edges, only: sequence, reached_count, loop_head
  use loops, only: front_of, is_outside
  implicit none
  private
  public :: add_distances_in_front

  integer, parameter :: most = 10                    ! new values of a loop

contains

  subroutine add_distances_in_front()                ! fronts of loops are known
    integer :: base(most), sum(most), count, i, h, b, v, k, last
    integer(int64) :: distance(most)
    count = 0
    last = 0
    do i = 1, reached_count
      b = sequence(i)
      h = loop_head(b)
      if (h == 0) cycle
      if (front_of(h) == 0) cycle
      if (h /= last) count = 0
      last = h
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == o_load .or. code_of(v) == o_store) then
          if (index_of(v) > 0 .and. n_of(v) /= 0) then
            call resolve(v)
            if (is_outside((x_of(v)), h)) then
              do k = 1, count
                if (base(k) == x_of(v) .and. distance(k) == n_of(v)) exit
              end do
              if (k > count .and. count < most) then
                count = count + 1
                base(k) = x_of(v)
                distance(k) = n_of(v)
                sum(k) = in_front((front_of(h)), (x_of(v)), (n_of(v)))
              end if
              if (k <= count) then
                x_of(v) = sum(k)
                n_of(v) = 0
              end if
            end if
          end if
        end if
        v = next_of(v)
      end do
    end do
  end subroutine add_distances_in_front

  function in_front(b, x, n) result(w)
    integer, intent(in) :: b, x
    integer(int64), intent(in) :: n
    integer :: w, c
    c = make_value(o_constant, t_i64, 0, 0, n)
    call link_last(b, c)
    w = make_value(o_add, t_u64, x, c, 0_int64)
    call link_last(b, w)
  end function in_front

end module arm64_addresses
