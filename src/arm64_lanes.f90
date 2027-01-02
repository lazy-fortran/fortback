! Instructions of ARM64 for operations with several lanes, up to 16 bytes. Registers d, x, y, z are the bits of v0 to v31.
module arm64_lanes
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, type_is_signed, t_f32, o_add, o_subtract, o_multiply, o_divide, o_and, o_or, o_xor, &
                o_shift_left, o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_square_root, o_smaller, o_larger
  use values, only: c_add_subtract
  use code_layout, only: power_of
  use arm64_instructions, only: word, three, second_register, place_register
  implicit none
  private
  public :: lanes_copy, lanes_bits, lanes_splat, lanes_splat_real, lanes_pair, lanes_lane, lanes_swap, lanes_operation, &
            lanes_multiply_long, lanes_fused, lanes_shift, lanes_compare, lanes_select, lanes_convert, lanes_reduce, &
            lanes_narrow_bits, lanes_lane_bits, lanes_by_lane
  public :: lanes_scratch

  integer, parameter :: lanes_scratch = 30, second_scratch = 29, third_scratch = 28, spare = 31        ! no value has them

  ! The bits of three registers are added, of each instruction the form for 8 bytes. full = 1: 16 bytes
  integer(int64), parameter :: i_add = 237011968, i_subtract = 773882880, i_multiply = 237018112, i_and = 236985344, &
                               i_or = 245373952, i_xor = 773856256, i_not = 773871616
  integer(int64), parameter :: i_real_add = 237032448, i_real_subtract = 245421056, i_real_multiply = 773905408, &
                               i_real_divide = 773913600, i_real_root = 782366720, i_real_negate = 782301184, &
                               i_add_product = 237030400, i_subtract_product = 245419008
  integer(int64), parameter :: i_equal = 773884928, i_greater = 236991488, i_greater_equal = 236993536, i_real_equal = 237036544, &
                               i_real_greater = 782296064, i_real_greater_equal = 773907456
  integer(int64), parameter :: i_take_by_d = 778050560, i_insert_if = 782244864, i_insert_if_not = 786439168
  integer(int64), parameter :: i_right_signed = 251659264, i_right = 788530176, i_left = 251679744, i_wider = 251700224, &
                               i_wider_unsigned = 788571136, i_narrower = 237053952
  integer(int64), parameter :: i_long_product = 782286848, i_real_wider = 241268736, i_real_narrower = 241264640, &
                               i_to_whole = 245479424, i_from_whole = 237099008
  integer(int64), parameter :: i_swap = 1845510144, i_two_low = 1321220096, i_two_high = 1321236480
  integer(int64), parameter :: i_high_from = 1847084032, i_second_lane = 1578632192

contains

  subroutine operate(code, full, size, d, x, y)      ! size: 0 to 3 for lanes of 1 to 8 bytes, or 0 and 1 for real numbers
    integer(int64), intent(in) :: code
    integer, intent(in) :: full, size, d, x, y
    call word(code + int(full, int64)*1073741824 + int(size, int64)*4194304 + int(y, int64)*65536 + 32*x + d)
  end subroutine operate

  function size_of(type) result(size)                ! as `operate` wants it
    integer, intent(in) :: type
    integer :: size
    size = power_of(int(type_bytes(type), int64))
    if (type_is_real(type)) size = size - 2
  end function size_of

  subroutine lanes_copy(d, x)
    integer, intent(in) :: d, x
    if (d /= x) call operate(i_or, 1, 0, d, x, x)
  end subroutine lanes_copy

  subroutine lanes_bits(d, x)                        ! the 64 bits of a whole register in the lowest lanes
    integer, intent(in) :: d, x
    call word(2657550336_int64 + 32*x + d)
  end subroutine lanes_bits

  subroutine lanes_narrow_bits(d, x, bytes)          ! the lower half of each lane
    integer, intent(in) :: d, x, bytes
    call operate(i_narrower, 0, power_of(int(bytes/2, int64)), d, x, 0)
  end subroutine lanes_narrow_bits

  subroutine lanes_splat(d, x, bytes)                ! x: a whole register
    integer, intent(in) :: d, x, bytes
    call word(1308625920_int64 + 65536_int64*bytes + 32*x + d)
  end subroutine lanes_splat

  subroutine lanes_splat_real(d, x, bytes)
    integer, intent(in) :: d, x, bytes
    call word(1308623872_int64 + 65536_int64*bytes + 32*x + d)
  end subroutine lanes_splat_real

  subroutine lanes_lane_bits(d, x, lane)             ! umov: lane 0 or 1 of two into a register for integers
    integer, intent(in) :: d, x, lane
    call word(1309162496_int64 + 1048576_int64*lane + 32*x + d)
  end subroutine lanes_lane_bits

  subroutine lanes_pair(d, x, y, lane)               ! lane 0 or 1 of x and of y
    integer, intent(in) :: d, x, y, lane
    if (lane == 0) call operate(i_two_low, 0, 0, d, x, y)
    if (lane == 1) call operate(i_two_high, 0, 0, d, x, y)
  end subroutine lanes_pair

  subroutine lanes_lane(d, x, lane)                  ! lane 0 or 1 of two as a number
    integer, intent(in) :: d, x, lane
    if (lane == 1) call operate(i_second_lane, 0, 0, d, x, 0)
    if (lane == 0) call lanes_copy(d, x)
  end subroutine lanes_lane

  subroutine lanes_swap(d, x)
    integer, intent(in) :: d, x
    call operate(i_swap, 0, 0, d, x, x)
  end subroutine lanes_swap

  subroutine lanes_operation(code, full, d, x, y, type)
    integer, intent(in) :: code, full, d, x, y, type
    integer :: size
    size = size_of(type)
    if (code == c_add_subtract) then                 ! the low lane of y with the other sign
      call turn_low_sign(lanes_scratch, y)
      call operate(i_real_add, 1, 1, d, x, lanes_scratch)
    else if (code == o_square_root) then
      call operate(i_real_root, full, size, d, x, 0)
    else if (type_is_real(type)) then
      if (code == o_add) call operate(i_real_add, full, size, d, x, y)
      if (code == o_subtract) call operate(i_real_subtract, full, size, d, x, y)
      if (code == o_multiply) call operate(i_real_multiply, full, size, d, x, y)
      if (code == o_divide) call operate(i_real_divide, full, size, d, x, y)
      if (code == o_xor) call operate(i_xor, full, 0, d, x, y)
      if (code == o_smaller .or. code == o_larger) then
        if (code == o_smaller) call lanes_compare(o_less, full, lanes_scratch, x, y, type)
        if (code == o_larger) call lanes_compare(o_greater, full, lanes_scratch, x, y, type)
        call lanes_select(d, x, y, lanes_scratch)
      end if
    else if (code == o_add) then
      call operate(i_add, full, size, d, x, y)
    else if (code == o_subtract) then
      call operate(i_subtract, full, size, d, x, y)
    else if (code == o_multiply) then
      call operate(i_multiply, full, size, d, x, y)
    else if (code == o_and) then
      call operate(i_and, full, 0, d, x, y)
    else if (code == o_or) then
      call operate(i_or, full, 0, d, x, y)
    else
      call operate(i_xor, full, 0, d, x, y)
    end if
  end subroutine lanes_operation

  subroutine turn_low_sign(d, x)                     ! of two real numbers with 8 bytes
    integer, intent(in) :: d, x
    call operate(i_real_negate, 1, 1, d, x, 0)
    call operate(i_high_from, 0, 0, d, x, 0)
  end subroutine turn_low_sign

  ! Two whole numbers of 64 bits, y without sign below 2**32. is_short: x also
  subroutine lanes_multiply_long(d, x, y, is_short)
    integer, intent(in) :: d, x, y
    logical, intent(in) :: is_short
    call operate(i_narrower, 0, 2, second_scratch, y, 0)
    if (.not. is_short) then                         ! the upper halves
      call shift(i_right, 1, 128 - 32, third_scratch, x)
      call operate(i_narrower, 0, 2, third_scratch, third_scratch, 0)
      call operate(i_long_product, 0, 0, third_scratch, third_scratch, second_scratch)
      call shift(i_left, 1, 64 + 32, third_scratch, third_scratch)
    end if
    call operate(i_narrower, 0, 2, lanes_scratch, x, 0)
    call operate(i_long_product, 0, 0, d, lanes_scratch, second_scratch)
    if (.not. is_short) call operate(i_add, 1, 3, d, d, third_scratch)
  end subroutine lanes_multiply_long

  !> d = x*y + z, signs = 1: z - x*y, 2: x*y - z, 3: x*y - z in the low lane, x*y + z in the high one. The instruction adds to d
  subroutine lanes_fused(d, x, y, z, signs, full, type)
    integer, intent(in) :: d, x, y, z, signs, full, type
    integer :: to
    to = d
    if (d == x .or. d == y) to = lanes_scratch
    if (signs < 2 .or. signs > 3) call lanes_copy(to, z)
    if (signs == 2) call operate(i_real_negate, full, size_of(type), to, z, 0)
    if (signs == 3) then
      if (to == z) to = lanes_scratch
      call turn_low_sign(to, z)
    end if
    if (signs == 1) call operate(i_subtract_product, full, size_of(type), to, x, y)
    if (signs >= 7) then                             ! fmla and fmls by lane 0
      call word(260050944_int64 + 1073741824_int64*full + 4194304*size_of(type) + 16384*(signs - 7) + 65536*y + 32*x + to)
    else if (signs > 3) then                             ! fcmla with 90 or 270 degrees
      call word(1858128896_int64 + 4096*(signs - 4) + 65536*y + 32*x + to)
    else if (signs /= 1) then
      call operate(i_add_product, full, size_of(type), to, x, y)
    end if
    call lanes_copy(d, to)
  end subroutine lanes_fused

  subroutine lanes_by_lane(d, x, y)                  ! x times lane 0 of y
    integer, intent(in) :: d, x, y
    call word(1338019840_int64 + 65536*y + 32*x + d)
  end subroutine lanes_by_lane

  subroutine shift(code, full, number, d, x)         ! number: size of a lane and distance, as the instruction wants them
    integer(int64), intent(in) :: code
    integer, intent(in) :: full, number, d, x
    call word(code + int(full, int64)*1073741824 + 65536_int64*number + 32*x + d)
  end subroutine shift

  subroutine lanes_shift(code, full, d, x, type, n)
    integer, intent(in) :: code, full, d, x, type, n
    integer :: bits
    bits = 8*type_bytes(type)
    if (code == o_shift_left) then
      call shift(i_left, full, bits + n, d, x)
    else if (type_is_signed(type)) then
      call shift(i_right_signed, full, 2*bits - n, d, x)
    else
      call shift(i_right, full, 2*bits - n, d, x)
    end if
  end subroutine lanes_shift

  subroutine lanes_compare(code, full, d, x, y, type)          ! all bits of a lane or none
    integer, intent(in) :: code, full, d, x, y, type
    integer(int64) :: equal, greater, greater_equal
    integer :: size
    size = size_of(type)
    equal = i_equal
    greater = i_greater
    greater_equal = i_greater_equal
    if (type_is_real(type)) then
      equal = i_real_equal
      greater = i_real_greater
      greater_equal = i_real_greater_equal
    end if
    if (code == o_equal .or. code == o_not_equal) then
      call operate(equal, full, size, d, x, y)
      if (code == o_not_equal) call operate(i_not, full, 0, d, d, 0)
    else if (code == o_greater) then
      call operate(greater, full, size, d, x, y)
    else if (code == o_less) then
      call operate(greater, full, size, d, y, x)
    else if (code == o_less_equal) then
      call operate(greater_equal, full, size, d, y, x)
    else
      call operate(greater_equal, full, size, d, x, y)
    end if
  end subroutine lanes_compare

  subroutine lanes_select(d, x, y, z)                ! x where z has bits, otherwise y
    integer, intent(in) :: d, x, y, z
    if (d == x) then
      call operate(i_insert_if_not, 1, 0, d, y, z)
    else if (d == y) then
      call operate(i_insert_if, 1, 0, d, x, z)
    else
      call lanes_copy(d, z)
      call operate(i_take_by_d, 1, 0, d, x, y)
    end if
  end subroutine lanes_select

  subroutine lanes_convert(d, x, from, to, lanes)
    integer, intent(in) :: d, x, from, to, lanes
    integer :: a, b, full
    a = type_bytes(from)
    b = type_bytes(to)
    full = 0
    if (lanes*a > 8) full = 1
    if (type_is_real(from) .and. type_is_real(to)) then
      if (b > a) call operate(i_real_wider, 0, 0, d, x, 0)
      if (b < a) call operate(i_real_narrower, 0, 0, d, x, 0)
      if (b == a) call lanes_copy(d, x)
    else if (type_is_real(from)) then                ! to 32 bits, cut off
      call operate(i_to_whole, full, a/8, d, x, 0)
      if (a == 8) call operate(i_narrower, 0, 2, d, d, 0)
    else if (type_is_real(to) .and. b == 8) then     ! from 32 bits
      call shift(i_wider, 0, 32, d, x)
      call operate(i_from_whole, 1, 1, d, d, 0)
    else if (type_is_real(to)) then
      call operate(i_from_whole, full, 0, d, x, 0)
    else if (b > a) then
      call wider(d, x, a, b, type_is_signed(from))
    else                                             ! the low half of each lane
      call operate(i_narrower, 0, power_of(int(b, int64)), d, x, 0)
    end if
  end subroutine lanes_convert

  subroutine wider(d, x, a, b, is_signed)            ! twice as wide in each step
    integer, intent(in) :: d, x, a, b
    logical, intent(in) :: is_signed
    integer :: now, from
    now = a
    from = x
    do while (now < b)
      if (is_signed) call shift(i_wider, 0, 8*now, d, from)
      if (.not. is_signed) call shift(i_wider_unsigned, 0, 8*now, d, from)
      from = d
      now = 2*now
    end do
  end subroutine wider

  subroutine lanes_reduce(d, x, code, type, lanes)   ! all lanes of x, 4 or 8 bytes each, to the register d of its kind
    integer, intent(in) :: d, x, code, type, lanes
    integer :: from
    integer(int64) :: way
    if (code == o_smaller .or. code == o_larger) then                   ! fminnmp, fmaxnmp. No lane is a NaN, or all are
      way = 0
      if (code == o_smaller) way = 8388608_int64
      from = x
      if (lanes == 4) then
        call operate(1847641088_int64 + way, 0, 0, spare, x, x)
        from = spare
      end if
      if (type == t_f32) call operate(2117126144_int64 + way, 0, 0, d, from, 0)
      if (type /= t_f32) call operate(2121320448_int64 + way, 0, 0, d, from, 0)
    else if (type_is_real(type)) then
      from = x
      if (lanes == 4) then
        call operate(1847645184_int64, 0, 0, spare, x, x)                 ! faddp, neighbours
        from = spare
      end if
      if (type == t_f32) call operate(2117130240_int64, 0, 0, d, from, 0)
      if (type /= t_f32) call operate(2121324544_int64, 0, 0, d, from, 0)
    else if (code == o_add) then
      if (type_bytes(type) == 8) call operate(1592899584_int64, 0, 0, spare, x, 0)
      if (type_bytes(type) == 4 .and. lanes == 4) call operate(1320269824_int64, 0, 0, spare, x, 0)
      if (type_bytes(type) == 4 .and. lanes == 2) call operate(245414912_int64, 0, 0, spare, x, x)
      if (type_bytes(type) == 8) call word(2657484800_int64 + 32*spare + d)
      if (type_bytes(type) == 4) call word(505806848_int64 + 32*spare + d)
    else                                             ! with halves of the register
      way = 3393224704_int64                         ! eor with a shift by 32
      if (code == o_and) way = 2319482880_int64
      if (code == o_or) way = 2856353792_int64
      call word(1309162496_int64 + 32*x + place_register)
      if (lanes*type_bytes(type) > 8) then
        call word(1310211072_int64 + 32*x + second_register)
        call three(way - 32768 - ishft(1_int64, 31), 1, place_register, place_register, second_register)
      end if
      if (type_bytes(type) == 4) call word(way + 65536_int64*place_register + 32*place_register + d)
      if (type_bytes(type) == 8) call three(704643072_int64, 1, d, 31, place_register)
    end if
  end subroutine lanes_reduce

end module arm64_lanes
