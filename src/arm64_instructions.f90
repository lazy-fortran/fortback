! Single instructions of ARM64, each as a line of four bytes for A2. Registers have the numbers of the values, see arm64_code.f90.
module arm64_instructions
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: put_byte_to, put_hexadecimal
  use a2_lines, only: a2_text
  implicit none
  private
  public :: word, three, two_reals, three_reals, add_number, set_number, copy, access, access_at, bit_field, choose
  public :: set_from_condition
  public :: x_of_register, place_register, second_register, call_register, real_spare

  ! Entry r + 1 has the bits that stand for register r, x0 to x28 or d0 to d31. The first three serve within one operation, as rax, rcx and rdx on
  ! x86-64. x19, x25, x26 and x28 are t0, t6, t7 and the stack pointer of A2. Calls keep x23, x24, x27 and x29. A2 uses x9
  integer, parameter :: register_bits(57) = [0, 1, 2, 27, 28, 29, 3, 4, 19, 10, 11, 12, 13, 14, 25, 26, &
                                               0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, &
                                             16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, &
                                             5, 6, 7, 8, 20, 21, 22, 23, 24]
  ! Bits of registers that no value has: for addresses, for a number within an instruction, for a real number
  integer, parameter :: place_register = 16, second_register = 17, call_register = 15, real_spare = 31

contains

  function x_of_register(r) result(bits)
    integer, intent(in) :: r
    integer :: bits
    bits = register_bits(r + 1)
  end function x_of_register

  function access_code(bytes, kind, is_real) result(code)
    integer, intent(in) :: bytes, kind
    logical, intent(in) :: is_real
    integer(int64) :: code
    integer :: size
    size = 0
    if (bytes == 2) size = 1
    if (bytes == 4) size = 2
    if (bytes == 8) size = 3
    code = 939524096 + ishft(int(size, int64), 30) + int(kind, int64)*4194304
    if (is_real) code = code + 67108864
    if (bytes == 16) code = code + 8388608           ! 16 bytes have the size 0 and a bit of their own
  end function access_code

  subroutine word(n)                                 ! lowest byte first
    integer(int64), intent(in) :: n
    integer :: i
    do i = 1, 4
      call put_hexadecimal(a2_text, iand(ishft(n, 8 - 8*i), 255_int64), 2)
      call put_byte_to(a2_text, 32)
    end do
    call put_byte_to(a2_text, 10)
  end subroutine word

  ! In all of the following, d, n and m are the bits of registers and wide = 1 means 64 bits

  subroutine three(code, wide, d, n, m)              ! code: of the form with 32 bits
    integer(int64), intent(in) :: code
    integer, intent(in) :: wide, d, n, m
    call word(code + ishft(int(wide, int64), 31) + int(m, int64)*65536 + 32*n + d)
  end subroutine three

  subroutine two_reals(code, wide, d, n)
    integer(int64), intent(in) :: code
    integer, intent(in) :: wide, d, n
    call word(code + int(wide, int64)*4194304 + 32*n + d)
  end subroutine two_reals

  subroutine three_reals(code, wide, d, n, m)
    integer(int64), intent(in) :: code
    integer, intent(in) :: wide, d, n, m
    call word(code + int(wide, int64)*4194304 + int(m, int64)*65536 + 32*n + d)
  end subroutine three_reals

  subroutine copy(d, n, wide)
    integer, intent(in) :: d, n, wide
    if (d == n) return
    call three(704643072_int64, wide, d, 31, n)      ! orr d, zero, n
  end subroutine copy

  subroutine set_number(d, number, wide)             ! up to four pieces of 16 bits
    integer, intent(in) :: d, wide
    integer(int64), intent(in) :: number
    integer(int64) :: n, piece, turned
    integer :: i, pieces, zeros, ones
    logical :: is_first
    n = number
    pieces = 4
    if (wide == 0) then
      n = iand(n, 4294967295_int64)
      pieces = 2
    end if
    zeros = 0
    ones = 0
    do i = 0, pieces - 1
      piece = iand(ishft(n, -16*i), 65535_int64)
      if (piece == 0) zeros = zeros + 1
      if (piece == 65535) ones = ones + 1
    end do
    is_first = .true.
    turned = 0
    if (ones > zeros) turned = 65535                 ! movn: all other bits are 1
    do i = 0, pieces - 1
      piece = iand(ishft(n, -16*i), 65535_int64)
      if (piece == turned) cycle
      if (is_first .and. turned == 0) call set_piece(1384120320_int64, wide, d, i, piece)
      if (is_first .and. turned /= 0) call set_piece(310378496_int64, wide, d, i, 65535 - piece)
      if (.not. is_first) call set_piece(1920991232_int64, wide, d, i, piece)
      is_first = .false.
    end do
    if (is_first .and. turned == 0) call set_piece(1384120320_int64, wide, d, 0, 0_int64)
    if (is_first .and. turned /= 0) call set_piece(310378496_int64, wide, d, 0, 0_int64)
  end subroutine set_number

  subroutine set_piece(code, wide, d, i, piece)
    integer(int64), intent(in) :: code, piece
    integer, intent(in) :: wide, d, i
    call word(code + ishft(int(wide, int64), 31) + int(i, int64)*2097152 + 32*piece + d)
  end subroutine set_piece

  subroutine add_number(d, n, number, wide)          ! d = n + number. d may be n, but neither the register for numbers
    integer, intent(in) :: d, n, wide
    integer(int64), intent(in) :: number
    integer(int64) :: code, rest
    if (number == 0) then
      call copy(d, n, wide)
      return
    end if
    if (number <= -16777216 .or. number >= 16777216) then
      call set_number(second_register, number, wide)
      call three(184549376_int64, wide, d, n, second_register)
      return
    end if
    code = 285212672                                 ! add
    if (number < 0) code = 1358954496                ! sub
    rest = abs(number)
    code = code + ishft(int(wide, int64), 31)
    if (rest >= 4096) then                           ! 12 bits with a shift by 12
      call word(code + 4194304 + (rest/4096)*1024 + 32*n + d)
      if (mod(rest, 4096_int64) /= 0) call word(code + mod(rest, 4096_int64)*1024 + 32*d + d)
    else
      call word(code + rest*1024 + 32*n + d)
    end if
  end subroutine add_number

  !> Load or store at the address in base + distance. bytes: 1 to 16. kind: 0 store, 1 load, 2 load with the sign up to 64 bits, 3 up
  !> to 32 bits. is_real: d is a register for real numbers
  subroutine access(bytes, kind, is_real, d, base, distance)
    integer, intent(in) :: bytes, kind, d, base
    logical, intent(in) :: is_real
    integer(int64), intent(in) :: distance
    integer(int64) :: code
    code = access_code(bytes, kind, is_real) + 32*base + d
    if (distance >= 0 .and. mod(distance, int(bytes, int64)) == 0 .and. distance/bytes < 4096) then
      call word(code + 16777216 + (distance/bytes)*1024)
    else if (distance >= -256 .and. distance <= 255) then
      call word(code + iand(distance, 511_int64)*4096)
    else
      call set_number(second_register, distance, 1)
      call word(code + 2123776 + int(second_register, int64)*65536)
    end if
  end subroutine access

  subroutine access_at(bytes, kind, is_real, d, base, index, is_scaled)      ! at base + index, or base + bytes*index
    integer, intent(in) :: bytes, kind, d, base, index
    logical, intent(in) :: is_real, is_scaled
    integer(int64) :: code
    code = access_code(bytes, kind, is_real) + 2123776 + int(index, int64)*65536 + 32*base + d
    if (is_scaled) code = code + 4096
    call word(code)
  end subroutine access_at

  subroutine bit_field(with_sign, wide, d, n, first, last)     ! ubfm, sbfm: shifts and shortening
    logical, intent(in) :: with_sign
    integer, intent(in) :: wide, d, n, first, last
    integer(int64) :: code
    code = 1392508928
    if (with_sign) code = 318767104
    if (wide == 1) code = code + 2151677952_int64
    call word(code + int(first, int64)*65536 + int(last, int64)*1024 + 32*n + d)
  end subroutine bit_field

  subroutine choose(wide, d, n, m, condition)        ! d = n if the condition holds, else m
    integer, intent(in) :: wide, d, n, m, condition
    call three(444596224_int64 + 4096*condition, wide, d, n, m)
  end subroutine choose

  subroutine set_from_condition(d, condition)        ! 1 if it holds, else 0
    integer, intent(in) :: d, condition
    call word(446629856_int64 + 4096*ieor(condition, 1) + d)
  end subroutine set_from_condition

end module arm64_instructions
