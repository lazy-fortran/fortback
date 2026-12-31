! Writes the bytes of single instructions for x86-64, each as a line for A2. Registers: 0 to 15, 16 to 31 for xmm0 to xmm15.
module instructions
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: put_byte_to, put_hexadecimal
  use a2_lines, only: a2_text, put_label
  implicit none
  private
  public :: vex_masked, vex_operand, m_label, is_wide_now, second_now
  public :: m_base, m_index, m_scale, m_distance, byte, number_bytes, end_line, begin_code, two, with_number, place_bytes, &
            at_place, with_memory, vex, vex_two, vex_number, vex_place

  integer :: m_base, m_index, m_scale                ! the present place in memory, m_index = -1: none
  integer(int64) :: m_distance
  integer :: m_label = 0                             ! > 0: the next vex_operand reads the constant with this label instead

  ! The upper halves of the registers with 32 bytes are in use. The older forms of the instructions for single real numbers keep
  ! them, which costs up to 250 cycles each on Zen 3, so the forms of AVX are written then
  logical :: is_wide_now = .false.
  integer :: second_now = -1                         ! first operand of the next such instruction that calculates with two, -1: r
  !$omp threadprivate(m_base, m_index, m_scale, m_distance, m_label, is_wide_now, second_now)

contains

  subroutine byte(n)
    integer, intent(in) :: n
    call put_hexadecimal(a2_text, int(n, int64), 2)
    call put_byte_to(a2_text, 32)
  end subroutine byte

  subroutine number_bytes(n, count)                  ! lowest first
    integer(int64), intent(in) :: n
    integer, intent(in) :: count
    integer :: i
    do i = 1, count
      call put_hexadecimal(a2_text, ishft(n, 8 - 8*i), 2)
      call put_byte_to(a2_text, 32)
    end do
  end subroutine number_bytes

  subroutine end_line()
    call put_byte_to(a2_text, 10)
  end subroutine end_line

  ! prefix: 0 or a byte in front. wide: 1 for 64 bits. code: one byte, or 3840 = 0f00 + the second one
  subroutine begin_code(prefix, wide, code, r, x, b, is_byte)
    integer, intent(in) :: prefix, wide, code, r, x, b
    logical, intent(in) :: is_byte                   ! sil, dil and bpl need the byte 40 in front
    integer :: rex
    if (is_wide_now .and. code >= 3840 .and. has_wide_form(code - 3840)) then
      call begin_wide_form(prefix, wide, code - 3840, r, x, b)
      return
    end if
    if (prefix > 0) call byte(prefix)
    rex = 8*wide
    if (iand(r, 8) /= 0) rex = rex + 4
    if (x >= 0) then
      if (iand(x, 8) /= 0) rex = rex + 2
    end if
    if (iand(b, 8) /= 0) rex = rex + 1
    if (rex > 0 .or. is_byte) call byte(64 + rex)
    if (code >= 256) call byte(code/256)
    call byte(iand(code, 255))
  end subroutine begin_code

  function has_wide_form(code) result(answer)        ! 0f + code works with xmm registers
    integer, intent(in) :: code
    logical :: answer
    answer = code == 16 .or. code == 17 .or. (code >= 40 .and. code <= 47) .or. (code >= 80 .and. code <= 95) .or. &
             code == 110 .or. code == 126 .or. code == 214
  end function has_wide_form

  subroutine begin_wide_form(prefix, wide, code, r, x, b)
    integer, intent(in) :: prefix, wide, code, r, x, b
    integer :: kind, second
    kind = 0
    if (prefix == 102) kind = 1
    if (prefix == 243) kind = 2
    if (prefix == 242) kind = 3
    second = 16                                      ! none, or the first operand of what calculates with two
    if (code == 42 .or. (code >= 84 .and. code <= 89) .or. (code >= 92 .and. code <= 95) .or. &
        ((code == 81 .or. code == 90) .and. kind >= 2)) then
      second = r
      if (second_now >= 0) second = second_now
    end if
    second_now = -1
    call vex(1, kind, wide, 0, code, r, second, x, b)
  end subroutine begin_wide_form

  subroutine two(prefix, wide, code, r, m)           ! two registers
    integer, intent(in) :: prefix, wide, code, r, m
    logical :: is_byte
    is_byte = .false.
    if (code == 4022 .or. code == 4030) is_byte = m >= 4 .and. m < 8           ! movzx and movsx of a byte
    call begin_code(prefix, wide, code, r, -1, m, is_byte)
    call byte(192 + 8*iand(r, 7) + iand(m, 7))
    call end_line()
  end subroutine two

  subroutine with_number(prefix, wide, extension, r, n)        ! add 0, or 1, and 4, sub 5, xor 6, cmp 7
    integer, intent(in) :: prefix, wide, extension, r
    integer(int64), intent(in) :: n
    if (n >= -128 .and. n <= 127) then
      call begin_code(prefix, wide, 131, 0, -1, r, .false.)
      call byte(192 + 8*extension + iand(r, 7))
      call number_bytes(n, 1)
    else
      call begin_code(prefix, wide, 129, 0, -1, r, .false.)
      call byte(192 + 8*extension + iand(r, 7))
      call number_bytes(n, 4)
    end if
    call end_line()
  end subroutine with_number

  subroutine place_bytes(r)                          ! of the present place in memory
    integer, intent(in) :: r
    integer :: mode, low, shift
    low = iand(m_base, 7)
    mode = 128
    if (m_distance >= -128 .and. m_distance <= 127) mode = 64
    if (m_distance == 0 .and. low /= 5) mode = 0
    if (m_index >= 0) then
      shift = 0
      if (m_scale == 2) shift = 64
      if (m_scale == 4) shift = 128
      if (m_scale == 8) shift = 192
      call byte(mode + 8*iand(r, 7) + 4)
      call byte(shift + 8*iand(m_index, 7) + low)
    else
      call byte(mode + 8*iand(r, 7) + low)
      if (low == 4) call byte(36)
    end if
    if (mode == 64) call number_bytes(m_distance, 1)
    if (mode == 128) call number_bytes(m_distance, 4)
  end subroutine place_bytes

  subroutine at_place(prefix, wide, code, r)         ! register r and the present place
    integer, intent(in) :: prefix, wide, code, r
    logical :: is_byte
    is_byte = code == 136 .and. r >= 4 .and. r < 8
    call begin_code(prefix, wide, code, r, m_index, m_base, is_byte)
    call place_bytes(r)
    call end_line()
  end subroutine at_place

  subroutine with_memory(prefix, wide, code, r, base, distance)
    integer, intent(in) :: prefix, wide, code, r, base
    integer(int64), intent(in) :: distance
    m_base = base
    m_index = -1
    m_scale = 1
    m_distance = distance
    call at_place(prefix, wide, code, r)
  end subroutine with_memory

  ! ------ Instructions with three operands and 32 bytes (VEX)

  ! group: 1 for 0f, 2 for 0f38, 3 for 0f3a. prefix: 0 none, 1 66, 2 f3, 3 f2. size: 1 for 32 bytes, 0 for 16. x: second operand,
  ! 16 if there is none. index and base: of the third one
  subroutine vex(group, prefix, wide, size, code, r, x, index, base)
    integer, intent(in) :: group, prefix, wide, size, code, r, x, index, base
    integer :: first, last
    first = 224 + group
    if (iand(r, 8) /= 0) first = first - 128
    if (index >= 0) then
      if (iand(index, 8) /= 0) first = first - 64
    end if
    if (iand(base, 8) /= 0) first = first - 32
    last = 8*(15 - iand(x, 15)) + 4*size + prefix
    if (group == 1 .and. wide == 0 .and. iand(first, 96) == 96) then
      call byte(197)
      call byte(iand(first, 128) + last)
    else
      call byte(196)
      call byte(first)
      call byte(128*wide + last)
    end if
    call byte(code)
  end subroutine vex

  subroutine vex_two(group, prefix, wide, size, code, r, x, y)
    integer, intent(in) :: group, prefix, wide, size, code, r, x, y
    call vex(group, prefix, wide, size, code, r, x, -1, y)
    call byte(192 + 8*iand(r, 7) + iand(y, 7))
    call end_line()
  end subroutine vex_two

  subroutine vex_number(group, prefix, wide, size, code, r, x, y, n)     ! with a byte behind it
    integer, intent(in) :: group, prefix, wide, size, code, r, x, y, n
    call vex(group, prefix, wide, size, code, r, x, -1, y)
    call byte(192 + 8*iand(r, 7) + iand(y, 7))
    call byte(n)
    call end_line()
  end subroutine vex_number

  subroutine vex_place(prefix, size, code, r)        ! register r and the present place
    integer, intent(in) :: prefix, size, code, r
    call vex(1, prefix, 0, size, code, r, 16, m_index, m_base)
    call place_bytes(r)
    call end_line()
  end subroutine vex_place

  subroutine vex_operand(group, prefix, wide, size, code, r, x)          ! registers r and x and the present place
    integer, intent(in) :: group, prefix, wide, size, code, r, x
    integer :: label
    label = m_label
    if (label > 0) then
      call vex(group, prefix, wide, size, code, r, x, -1, 0)
      call byte(5 + 8*iand(r, 7))                    ! [rip + distance]
      call put_label('>', label)
      m_label = 0
      return
    end if
    call vex(group, prefix, wide, size, code, r, x, m_index, m_base)
    call place_bytes(r)
    call end_line()
  end subroutine vex_operand

  subroutine vex_masked(wide, size, code, r, mask)   ! as vex_place, for the lanes whose first bit the register mask has
    integer, intent(in) :: wide, size, code, r, mask
    call vex(2, 1, wide, size, code, r, mask, m_index, m_base)
    call place_bytes(r)
    call end_line()
  end subroutine vex_masked

end module instructions
