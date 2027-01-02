! Instructions of AVX2 for operations with several lanes. Registers d, x, y, z: 16 to 31. scratch is free for each operation.
module wide_code
  use ir, only: type_bytes, type_is_real, type_is_signed, t_f32, o_add, o_subtract, o_multiply, o_divide, o_and, o_or, o_xor, &
                o_shift_left, o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_square_root, o_smaller, o_larger
  use values, only: c_add_subtract
  use instructions, only: byte, end_line, vex_two, vex_number, vex_place, vex_masked, vex_operand
  implicit none
  private
  public :: scratch, in_memory, wide_copy, wide_load, wide_store, wide_splat, wide_reduce, wide_operation, wide_shift, &
            long_now, wide_pair, wide_halves, wide_half, wide_twice, wide_swap, wide_lane, &
            wide_compare, wide_select, wide_convert, wide_multiply_long, write_fused, wide_load_some, wide_store_some, wide_bits, &
            wide_signs, wide_lane_bits, wide_lanes_of_two, wide_multiply_short

  integer, parameter :: scratch = 31, none = 16, in_memory = -1            ! in_memory: an operand at the present place

  integer :: long_now = 1                            ! 0: instructions for 16 bytes, which take less time on some processors

contains

  function power_of(bytes) result(k)                 ! 0 to 3 for 1, 2, 4 and 8
    integer, intent(in) :: bytes
    integer :: k
    k = 0
    if (bytes == 2) k = 1
    if (bytes == 4) k = 2
    if (bytes == 8) k = 3
  end function power_of

  subroutine wide_copy(d, x)
    integer, intent(in) :: d, x
    call copy_long(d, x, long_now)
  end subroutine wide_copy

  subroutine copy_long(d, x, long)
    integer, intent(in) :: d, x, long
    if (d /= x) call vex_two(1, 1, 0, long, 111, d, none, x)              ! vmovdqa
  end subroutine copy_long

  subroutine wide_load(d, bytes)                     ! from the present place
    integer, intent(in) :: d, bytes
    if (bytes == 32) call vex_place(2, 1, 111, d)    ! vmovdqu
    if (bytes == 16) call vex_place(2, 0, 111, d)
    if (bytes == 8) call vex_place(2, 0, 126, d)     ! vmovq
    if (bytes == 4) call vex_place(1, 0, 110, d)     ! vmovd
  end subroutine wide_load

  subroutine wide_store(x, bytes)
    integer, intent(in) :: x, bytes
    if (bytes == 32) call vex_place(2, 1, 127, x)
    if (bytes == 16) call vex_place(2, 0, 127, x)
    if (bytes == 8) call vex_place(1, 0, 214, x)
    if (bytes == 4) call vex_place(1, 0, 126, x)
  end subroutine wide_store

  ! Only the lanes that the mask has, 4 or 8 bytes each. The others are 0 after a load, and their memory is not touched
  subroutine wide_load_some(d, mask, bytes, lanes)
    integer, intent(in) :: d, mask, bytes, lanes
    call vex_masked(bytes/8, lanes*bytes/32, 140, d, mask)                ! vpmaskmovd, vpmaskmovq
  end subroutine wide_load_some

  subroutine wide_store_some(x, mask, bytes, lanes)
    integer, intent(in) :: x, mask, bytes, lanes
    call vex_masked(bytes/8, lanes*bytes/32, 142, x, mask)
  end subroutine wide_store_some

  subroutine wide_bits(d, x)                         ! the 64 bits of a whole register in the lowest lanes
    integer, intent(in) :: d, x
    call vex_two(1, 1, 1, 0, 110, d, none, x)        ! vmovq
  end subroutine wide_bits

  subroutine wide_signs(r, x, bytes, lanes)          ! the first bits of all lanes, in the register r for whole numbers
    integer, intent(in) :: r, x, bytes, lanes
    call vex_two(1, bytes/8, 0, bytes*lanes/32, 80, r, none, x)                 ! vmovmskps, vmovmskpd
  end subroutine wide_signs

  subroutine wide_splat(d, x, bytes)                 ! x: any register, or in_memory for 4 and 8 bytes
    integer, intent(in) :: d, x, bytes
    integer, parameter :: codes(4) = [120, 121, 88, 89]
    integer :: from
    if (x == in_memory) then
      call vex_operand(2, 1, 0, 1, codes(1 + power_of(bytes)), d, none)
      return
    end if
    from = x
    if (x < 16) then
      call vex_two(1, 1, bytes/8, 0, 110, d, none, x)                     ! vmovd, vmovq
      from = d
    end if
    call vex_two(2, 1, 0, 1, codes(1 + power_of(bytes)), d, none, from)       ! vpbroadcast
  end subroutine wide_splat

  subroutine wide_halves(d, x, y)                    ! two times 16 bytes
    integer, intent(in) :: d, x, y
    if (y == in_memory) then
      call vex_operand(3, 1, 0, 1, 24, d, x)
      call byte(1)
      call end_line()
    else
      call vex_number(3, 1, 0, 1, 24, d, x, y, 1)    ! vinsertf128
    end if
  end subroutine wide_halves

  subroutine wide_lanes_of_two(d, x, y, lane)        ! lane 0 or 1 of each 16 bytes of x, and beside it that of y
    integer, intent(in) :: d, x, y, lane
    call vex_two(1, 1, 0, long_now, 20 + lane, d, x, y)                   ! vunpcklpd, vunpckhpd
  end subroutine wide_lanes_of_two

  subroutine wide_half(d, x, half)                   ! 0 or 1: 16 bytes of x
    integer, intent(in) :: d, x, half
    if (half == 1) call vex_number(3, 1, 0, 1, 25, x, none, d, 1)         ! vextractf128
    if (half == 0) call copy_long(d, x, 0)
  end subroutine wide_half

  subroutine wide_pair(d, x, y)                      ! two real numbers of 8 bytes
    integer, intent(in) :: d, x, y
    call vex_two(1, 1, 0, 0, 20, d, x, y)            ! vunpcklpd
  end subroutine wide_pair

  subroutine wide_lane(d, x, lane)                   ! lane 0 or 1 of two as a number
    integer, intent(in) :: d, x, lane
    if (lane == 1) call vex_two(1, 1, 0, 0, 21, d, x, x)                  ! vunpckhpd
    if (lane == 0 .and. d /= x) call vex_two(1, 1, 0, 0, 40, d, none, x)  ! vmovapd
  end subroutine wide_lane

  subroutine wide_lane_bits(d, x)                    ! lane 1 of two into a register for integers
    integer, intent(in) :: d, x
    call vex_number(3, 1, 1, 0, 22, x, none, d, 1)   ! vpextrq
  end subroutine wide_lane_bits

  subroutine wide_swap(d, x, which)                  ! 0: the two lanes of each 16 bytes, 1: these themselves, 2: the middle two
    integer, intent(in) :: d, x, which
    if (which == 3) call vex_number(3, 1, 1, 1, 1, d, none, x, 80)        ! the two of x, each twice
    if (which == 2) call vex_number(3, 1, 1, 1, 1, d, none, x, 216)       ! vpermpd
    if (which == 1) call vex_number(3, 1, 0, 1, 6, d, x, x, 1)            ! vperm2f128
    if (which == 0) call vex_number(1, 1, 0, long_now, 198, d, x, x, 5) ! vshufpd
  end subroutine wide_swap

  subroutine wide_twice(d)                           ! the lower 16 bytes also as the upper ones
    integer, intent(in) :: d
    call vex_number(3, 1, 0, 1, 24, d, d, d, 1)      ! vinsertf128
  end subroutine wide_twice

  function whole_code(code, k) result(c)             ! of an operation with whole numbers, k: power_of(bytes)
    integer, intent(in) :: code, k
    integer :: c
    integer, parameter :: adds(4) = [252, 253, 254, 212]
    c = 0
    if (code == o_add) c = adds(k + 1)
    if (code == o_subtract) c = 248 + k
    if (code == o_and) c = 219
    if (code == o_or) c = 235
    if (code == o_xor) c = 239
    if (code == o_multiply .and. k == 1) c = 213
  end function whole_code

  subroutine operate(group, prefix, wide, size, code, d, x, y)           ! y: a register or in_memory
    integer, intent(in) :: group, prefix, wide, size, code, d, x, y
    if (y == in_memory) call vex_operand(group, prefix, wide, size, code, d, x)
    if (y /= in_memory) call vex_two(group, prefix, wide, size, code, d, x, y)
  end subroutine operate

  subroutine wide_operation(code, d, x, y, type)     ! y: also in_memory
    integer, intent(in) :: code, d, x, y, type
    integer :: c, prefix
    if (type_is_real(type)) then
      prefix = 1
      if (type == t_f32) prefix = 0
      if (code == o_square_root) then
        call vex_two(1, prefix, 0, long_now, 81, d, none, x)
        return
      end if
      c = 88
      if (code == o_multiply) c = 89
      if (code == o_subtract) c = 92
      if (code == o_divide) c = 94
      if (code == c_add_subtract) c = 208
      if (code == o_xor) c = 87
      if (code == o_smaller) c = 93
      if (code == o_larger) c = 95
      call operate(1, prefix, 0, long_now, c, d, x, y)
    else if (code == o_multiply .and. type_bytes(type) == 4) then
      call operate(2, 1, 0, 1, 64, d, x, y)          ! vpmulld
    else
      call operate(1, 1, 0, long_now, whole_code(code, power_of(type_bytes(type))), d, x, y)
    end if
  end subroutine wide_operation

  subroutine wide_multiply_short(d, x, y)            ! whole numbers of 64 bits, both without sign below 2**32. y: also in_memory
    integer, intent(in) :: d, x, y
    call operate(1, 1, 0, 1, 244, d, x, y)           ! vpmuludq
  end subroutine wide_multiply_short

  subroutine wide_multiply_long(d, x, y)             ! only y is below 2**32
    integer, intent(in) :: d, x, y
    call vex_number(1, 1, 0, 1, 115, 2, scratch, x, 32)                   ! the upper halves
    call vex_two(1, 1, 0, 1, 244, scratch, scratch, y)
    call vex_number(1, 1, 0, 1, 115, 6, scratch, scratch, 32)
    call vex_two(1, 1, 0, 1, 244, d, x, y)
    call vex_two(1, 1, 0, 1, 212, d, d, scratch)
  end subroutine wide_multiply_long

  ! d = x*y + z, signs = 1: -x*y + z, 2: x*y - z, 6: -x*y - z. Its instruction puts the result into one of its operands. y or z can be in_memory
  subroutine write_fused(d, x, y, z, signs, bytes, is_wide)
    integer, intent(in) :: d, x, y, z, signs, bytes
    logical, intent(in) :: is_wide
    integer :: code, double, long
    code = 184                                       ! b8: d = x*y + d
    if (signs == 1) code = 188
    if (signs == 2) code = 186
    if (signs == 6) code = 190
    double = 0
    if (bytes == 8) double = 1
    if (signs == 3) code = 182
    long = long_now
    if (.not. is_wide) then
      code = code + 1
      long = 0
    end if
    if (z == in_memory) then                         ! a8: d = d*y + place
      if (d == y) then
        call vex_operand(2, 1, double, long, code - 16, d, x)
      else
        call copy_long(d, x, long)
        call vex_operand(2, 1, double, long, code - 16, d, y)
      end if
    else if (y == in_memory .and. d == x) then       ! 98: d = d*place + z
      call vex_operand(2, 1, double, long, code - 32, d, z)
    else if (y == in_memory) then
      call copy_long(d, z, long)
      call vex_operand(2, 1, double, long, code, d, x)
    else if (d == z) then
      call vex_two(2, 1, double, long, code, d, x, y)
    else if (d == x) then
      call vex_two(2, 1, double, long, code - 16, d, y, z)                ! a8: d = x*d + y
    else if (d == y) then
      call vex_two(2, 1, double, long, code - 16, d, x, z)
    else
      call copy_long(d, z, long)
      call vex_two(2, 1, double, long, code, d, x, y)
    end if
  end subroutine write_fused

  subroutine wide_shift(code, d, x, type, n)         ! at least 2 bytes. The result is the second operand of the instruction
    integer, intent(in) :: code, d, x, type, n
    integer :: way
    way = 2
    if (type_is_signed(type)) way = 4
    if (code == o_shift_left) way = 6
    call vex_number(1, 1, 0, long_now, 112 + power_of(type_bytes(type)), way, d, x, n)
  end subroutine wide_shift

  subroutine wide_compare(code, d, x, y, type)
    integer, intent(in) :: code, d, x, y, type
    integer :: k, prefix, n
    if (type_is_real(type)) then
      prefix = 1
      if (type == t_f32) prefix = 0
      n = 13                                         ! greater or equal
      if (code == o_equal) n = 0
      if (code == o_not_equal) n = 4
      if (code == o_less) n = 1
      if (code == o_less_equal) n = 2
      if (code == o_greater) n = 14
      call vex_number(1, prefix, 0, 1, 194, d, x, y, n)
      return
    end if
    k = power_of(type_bytes(type))
    if (code == o_equal .or. code == o_not_equal) then
      if (k == 3) call vex_two(2, 1, 0, 1, 41, d, x, y)
      if (k < 3) call vex_two(1, 1, 0, 1, 116 + k, d, x, y)
    else if (code == o_greater .or. code == o_less_equal) then
      call greater(k, d, x, y)
    else
      call greater(k, d, y, x)
    end if
    if (code == o_equal .or. code == o_greater .or. code == o_less) return
    call vex_two(1, 1, 0, 1, 118, scratch, scratch, scratch)              ! all bits
    call vex_two(1, 1, 0, 1, 239, d, d, scratch)
  end subroutine wide_compare

  subroutine greater(k, d, x, y)
    integer, intent(in) :: k, d, x, y
    if (k == 3) call vex_two(2, 1, 0, 1, 55, d, x, y)
    if (k < 3) call vex_two(1, 1, 0, 1, 100 + k, d, x, y)
  end subroutine greater

  subroutine wide_select(d, x, y, z)                 ! x where z has bits, otherwise y
    integer, intent(in) :: d, x, y, z
    call vex_number(3, 1, 0, 1, 76, d, y, x, 16*iand(z, 15))              ! vpblendvb
  end subroutine wide_select

  ! fit: 0 only the low bits count, 1 the numbers fit with their sign, 2 without sign
  subroutine wide_convert(d, x, from, to, lanes, fit)
    integer, intent(in) :: d, x, from, to, lanes, fit
    integer :: a, b, size
    a = type_bytes(from)
    b = type_bytes(to)
    if (type_is_real(from) .and. type_is_real(to)) then
      size = lanes*max(a, b)/32
      if (b > a) call vex_two(1, 0, 0, size, 90, d, none, x)
      if (b < a) call vex_two(1, 1, 0, size, 90, d, none, x)
    else if (type_is_real(from)) then                ! to 32 bits, cut off
      if (a == 4) call vex_two(1, 2, 0, lanes/8, 91, d, none, x)
      if (a == 8) call vex_two(1, 1, 0, lanes/4, 230, d, none, x)
    else if (type_is_real(to)) then
      if (b == 4) call vex_two(1, 0, 0, lanes/8, 91, d, none, x)
      if (b == 8) call vex_two(1, 2, 0, lanes/4, 230, d, none, x)
    else if (b > a) then
      call wider(d, x, a, b, lanes*b/32, type_is_signed(from))
    else
      call narrower(d, x, a, lanes*a/32, fit)
    end if
  end subroutine wide_convert

  subroutine wider(d, x, a, b, size, is_signed)
    integer, intent(in) :: d, x, a, b, size
    logical, intent(in) :: is_signed
    integer :: code
    code = 32                                        ! vpmovsx: from 1 byte to 2, 4, 8, from 2 to 4, 8, from 4 to 8
    if (a == 1) code = code + power_of(b) - 1
    if (a == 2) code = code + power_of(b) + 1
    if (a == 4) code = code + 5
    if (.not. is_signed) code = code + 16
    call vex_two(2, 1, 0, size, code, d, none, x)
  end subroutine wider

  subroutine narrower(d, x, a, size, fit)            ! from a bytes to half of them
    integer, intent(in) :: d, x, a, size, fit
    integer :: from
    from = x
    if (a == 8) then
      call vex_number(1, 0, 0, size, 198, d, x, x, 136)                   ! vshufps: the low halves
    else if (a == 4) then
      if (fit == 2) then
        call vex_two(2, 1, 0, size, 43, d, x, x)     ! vpackusdw
      else
        if (fit == 0) then
          call vex_number(1, 1, 0, size, 114, 6, scratch, x, 16)          ! the sign of the lower half goes up
          call vex_number(1, 1, 0, size, 114, 4, scratch, scratch, 16)
          from = scratch
        end if
        call vex_two(1, 1, 0, size, 107, d, from, from)                   ! vpackssdw
      end if
    else if (fit == 1) then
      call vex_two(1, 1, 0, size, 99, d, x, x)       ! vpacksswb
    else
      if (fit == 0) then
        call vex_two(1, 1, 0, 1, 118, scratch, scratch, scratch)
        call vex_number(1, 1, 0, 1, 113, 2, scratch, scratch, 8)          ! 255 in each lane
        call vex_two(1, 1, 0, size, 219, scratch, scratch, x)
        from = scratch
      end if
      call vex_two(1, 1, 0, size, 103, d, from, from)                     ! vpackuswb
    end if
    if (size == 1) call vex_number(3, 1, 1, 1, 0, d, none, d, 216)        ! vpermq: both halves of the register
  end subroutine narrower

  subroutine wide_reduce(d, x, code, type, lanes)    ! all lanes of x, 4 or 8 bytes each, to the register d
    integer, intent(in) :: d, x, code, type, lanes
    integer :: from, k, half, bytes
    bytes = type_bytes(type)
    if (type_is_real(type)) then
      k = 88
      if (code == o_smaller) k = 93
      if (code == o_larger) k = 95
      call join_all(k, d, x, bytes/8, lanes*bytes/32, lanes)
      return
    end if
    from = x
    k = whole_code(code, power_of(bytes))
    if (lanes*bytes == 32) then
      call vex_number(3, 1, 0, 1, 57, x, none, scratch, 1)                ! vextracti128
      call vex_two(1, 1, 0, 0, k, scratch, scratch, x)
      from = scratch
    end if
    half = scratch
    if (from == scratch) half = 16
    call vex_number(1, 1, 0, 0, 112, half, none, from, 78)                ! vpshufd: the upper half
    call vex_two(1, 1, 0, 0, k, scratch, from, half)
    if (bytes == 4) then
      call vex_number(1, 1, 0, 0, 112, 16, none, scratch, 225)
      call vex_two(1, 1, 0, 0, k, scratch, scratch, 16)
    end if
    call vex_two(1, 1, bytes/8, 0, 126, scratch, none, d)
  end subroutine wide_reduce

  subroutine join_all(code, d, x, prefix, size, lanes)         ! real numbers. prefix: 1 for 8 bytes each
    integer, intent(in) :: code, d, x, prefix, size, lanes
    integer :: left
    call wide_copy(scratch, x)
    left = lanes
    if (size == 1) then
      call vex_number(3, 1, 0, 1, 25, scratch, none, 16, 1)               ! vextractf128
      call vex_two(1, prefix, 0, 0, code, scratch, scratch, 16)
      left = left/2
    end if
    if (left == 4) then
      call vex_number(1, 1, 0, 0, 112, 16, none, scratch, 78)             ! vpshufd: the upper half
      call vex_two(1, prefix, 0, 0, code, scratch, scratch, 16)
      left = 2
    end if
    if (prefix == 1) call vex_number(1, 1, 0, 0, 112, 16, none, scratch, 78)
    if (prefix == 0) call vex_number(1, 1, 0, 0, 112, 16, none, scratch, 225)
    call vex_two(1, 2 + prefix, 0, 0, code, d, scratch, 16)
  end subroutine join_all

end module wide_code
