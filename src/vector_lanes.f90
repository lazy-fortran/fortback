! How many bytes each number of a loop gets in a register. Often the range of the operands shows that 16 or 32 bits are enough,
! although the program calculates with 64.
module vector_lanes
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_u64, o_load, o_store, o_multiply, o_and, o_shift_left, o_shift_right, o_equal, &
                o_greater_equal, o_convert, o_negate, o_call
  use values, only: code_of, type_of, x_of, y_of, z_of, a_of, n_of, next_of, before_of, first_of, last_of, is_constant, c_phi, &
                    c_select, c_bits, c_rare
  use number_ranges, only: endless, find_range_as, find_bits, is_never_negative, has_32_bits
  use vector_loops, only: widest, r_fixed, r_linear, r_vector, r_mask, r_sum, r_ordered, role, need, lane, stride, role_of, &
                          as_vector, part_sum, is_gathered
  implicit none
  private
  public :: choose_lanes
  public :: together

  integer :: together                                ! rounds at once
  integer :: floor_of_lanes                          ! bytes that no lane goes below
  !$omp threadprivate(together, floor_of_lanes)

contains

  function bytes_for(bits) result(bytes)
    integer, intent(in) :: bits
    integer :: bytes
    bytes = 1
    if (bits > 8) bytes = 2
    if (bits > 16) bytes = 4
    if (bits > 32) bytes = 8
  end function bytes_for

  subroutine ask(x, bits, h)                         ! the lowest bits of a whole number, the others in its lanes can be anything
    integer, intent(in) :: x, bits, h
    integer :: enough
    if (role_of(x, h) == r_fixed) return
    call find_bits(x, (type_of(x)), .false., enough)
    if (bits < enough) need(x) = max(need(x), bits)
    if (bits >= enough) call ask_whole(x, enough, h)
  end subroutine ask

  subroutine ask_whole(x, bits, h)                   ! these bits show the number, and its lanes have to show it too
    integer, intent(in) :: x, bits, h
    if (role_of(x, h) == r_fixed) return
    need(x) = max(need(x), 8*max(bytes_for(bits), least_lane(x)))
  end subroutine ask_whole

  function least_lane(v) result(bytes)               ! narrower ones than the loop needs anyway only cost conversions
    integer, intent(in) :: v
    integer :: bytes
    bytes = min(floor_of_lanes, type_bytes(type_of(v)))
    if (code_of(v) == o_multiply .or. code_of(v) == o_shift_left .or. code_of(v) == o_shift_right) bytes = max(bytes, 2)
  end function least_lane

  function lane_for(v, bits) result(bytes)
    integer, intent(in) :: v, bits
    integer :: bytes
    bytes = max(bytes_for(bits), least_lane(v))
  end function lane_for

  ! First the narrowest lanes, then all as wide as the widest of these, if the loop then still does as many rounds at once
  subroutine choose_lanes(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: rounds, round, v
    floor_of_lanes = 1
    call find_lanes(h, fits)
    if (.not. fits) return
    rounds = together
    do round = 1, 2
      floor_of_lanes = widest/rounds
      if (round == 2) floor_of_lanes = 1
      v = first_of(h)
      do while (v > 0)
        need(v) = 0
        lane(v) = 0
        v = next_of(v)
      end do
      call find_lanes(h, fits)
      if (fits .and. together == rounds) return
    end do
  end subroutine choose_lanes

  subroutine find_lanes(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: v, most, x, term
    fits = .true.
    v = last_of(h)
    do while (v > 0 .and. fits)                      ! what uses a value stands behind it
      if (role_of(v, h) == r_vector .or. role(v) == r_mask) then
        call find_lane(v, h, fits)
      else if (role(v) == r_sum .and. code_of(v) /= c_phi) then
        lane(v) = type_bytes(type_of(v))
        call find_lane_of_sum(v, h, fits)
      else if (role(v) == r_ordered .and. code_of(v) /= c_phi) then
        lane(v) = type_bytes(type_of(v))
        call part_sum(v, h, x, term)
        fits = role_of(term, h) == r_vector
      else if (role(v) == r_sum .or. role(v) == r_ordered) then
        lane(v) = type_bytes(type_of(v))
      else if (role_of(v, h) == r_linear .and. need(v) > 0) then
        lane(v) = lane_for(v, (need(v)))
        if (lane(v) > type_bytes(type_of(v))) fits = .false.
      end if
      v = before_of(v)
    end do
    if (.not. fits) return
    most = 1
    v = first_of(h)
    do while (v > 0)
      most = max(most, lane(v))
      v = next_of(v)
    end do
    together = widest/most
    v = first_of(h)
    do while (v > 0)
      if (code_of(v) == o_call .and. lane(v)*together /= widest) fits = .false.
      if (role_of(v, h) == r_linear .and. lane(v) > 0) then    ! the distances of the lanes have to fit into one byte each
        if (together > 8 .or. lane(v) < 4 .or. abs(stride(v)) > 15) fits = .false.
      end if
      v = next_of(v)
    end do
  end subroutine find_lanes

  subroutine find_lane_of_sum(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: x
    x = x_of(v)
    if (role_of(x, h) == r_sum) x = y_of(v)
    if (as_vector(role_of(x, h)) /= r_vector) fits = .false.
    if (fits .and. .not. type_is_real(type_of(v))) call ask(x, 8*type_bytes(type_of(v)), h)
  end subroutine find_lane_of_sum

  subroutine find_lane(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: code, x, y, bits, n, k, type
    logical :: is_real
    code = code_of(v)
    type = type_of(v)
    x = x_of(v)
    y = y_of(v)
    n = need(v)
    is_real = type_is_real(type)
    if (code == o_load) then
      lane(v) = type_bytes(type)
      if (is_gathered(v, h)) call ask(x, 64, h)
      return
    else if (code == o_store) then
      lane(v) = type_bytes(type)
      if (.not. is_real) call ask(y, 8*type_bytes(type), h)
      if (z_of(v) > 0) need(z_of(v)) = max(need(z_of(v)), lane(v))
      return
    else if (role(v) == r_mask) then
      call find_lane_of_mask(v, h, fits)
      return
    else if (code == c_rare) then
      lane(v) = type_bytes(type)
      need(z_of(v)) = max(need(z_of(v)), lane(v))
      if (lane(v) /= 8) fits = .false.
      return
    else if (code == c_bits) then
      lane(v) = type_bytes(type)
      if (is_real) call ask(x, 8*lane(v), h)
      return
    else if (code == c_select) then
      lane(v) = lane_for(v, n)
      if (is_real) lane(v) = type_bytes(type)
      if (.not. is_real) call ask(x, n, h)
      if (.not. is_real) call ask(y, n, h)
      need(z_of(v)) = max(need(z_of(v)), lane(v))
      return
    else if (code == o_convert) then
      call find_lane_of_convert(v, h, fits)
      return
    else if (is_real) then
      lane(v) = type_bytes(type)
      return
    end if
    select case (code)
    case (o_shift_right)
      k = int(n_of(y))
      call find_bits(x, type, .false., bits)
      bits = min(bits, n + k)
      lane(v) = lane_for(v, bits)
      call ask(x, bits, h)
      if (lane(v) == 8 .and. .not. is_never_negative(x, type)) fits = .false.
    case (o_shift_left, o_negate)
      lane(v) = lane_for(v, n)
      call ask(x, n, h)
    case (o_and)
      lane(v) = lane_for(v, n)
      bits = n
      if (is_constant(y)) then
        if (n_of(y) >= 0) then
          do while (bits > 1)
            if (ishft(n_of(y), 1 - bits) /= 0) exit
            bits = bits - 1
          end do
        end if
      end if
      call ask(x, bits, h)
      call ask(y, n, h)
    case default
      lane(v) = lane_for(v, n)
      if (code == o_multiply .and. lane(v) == 8) then
        if (.not. has_32_bits(y)) fits = .false.
      end if
      call ask(x, n, h)
      call ask(y, n, h)
    end select
    if (lane(v) > type_bytes(type)) fits = .false.
  end subroutine find_lane

  subroutine find_lane_of_mask(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: x, y, first, second
    integer(int64) :: low, high
    x = x_of(v)
    y = y_of(v)
    if (code_of(v) < o_equal .or. code_of(v) > o_greater_equal) then
      lane(v) = need(v)
      need(x) = max(need(x), need(v))
      if (role_of(y, h) == r_mask) need(y) = max(need(y), need(v))
      if (need(v) == 0) fits = .false.
      return
    end if
    if (type_is_real(a_of(v))) then
      lane(v) = type_bytes(a_of(v))
      return
    end if
    if (a_of(v) == t_u64) then                       ! the instructions compare with a sign
      call find_range_as(x, t_u64, 8, low, high)
      if (high == endless) fits = .false.
      call find_range_as(y, t_u64, 8, low, high)
      if (high == endless) fits = .false.
    end if
    call find_bits(x, (a_of(v)), .true., first)
    call find_bits(y, (a_of(v)), .true., second)
    lane(v) = max(bytes_for(max(first, second)), min(floor_of_lanes, type_bytes(a_of(v))))
    call ask_whole(x, first, h)
    call ask_whole(y, second, h)
  end subroutine find_lane_of_mask

  subroutine find_lane_of_convert(v, h, fits)
    integer, intent(in) :: v, h
    logical, intent(inout) :: fits
    integer :: from, to, bits, x
    x = x_of(v)
    from = a_of(v)
    to = type_of(v)
    if (as_vector(role_of(x, h)) /= r_vector) fits = .false.
    if (.not. fits) return
    if (type_is_real(from) .and. type_is_real(to)) then
      lane(v) = type_bytes(to)
    else if (type_is_real(from)) then
      lane(v) = 4
      if (need(v) > 32 .or. type_bytes(to) < 4) fits = .false.
    else if (type_is_real(to)) then
      lane(v) = type_bytes(to)
      call find_bits(x, from, .true., bits)
      if (bits > 32) fits = .false.
      call ask_whole(x, bits, h)
    else
      lane(v) = lane_for(v, need(v))
      call ask(x, min(need(v), 8*type_bytes(from)), h)
    end if
  end subroutine find_lane_of_convert

end module vector_lanes
