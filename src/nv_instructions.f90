! The instructions of NVIDIA cards of the generation Blackwell, shader model 12.0, as 16 bytes each.
!
! Facts from: Mesa 26.3.3, src/nouveau/compiler/nak/sm70_encode.rs (MIT): codes of the instructions and places of the fields,
! nak_private.h (MIT): numbers of the special registers.
module nv_instructions
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: nv_operand, nv_instruction, nv_bytes, no_register, always, no_barrier, all_barriers, every_predicate
  public :: nothing, register, number, negated, absolute, encode_instruction, guarded
  public :: real_sum, real_product, real_fused, real_extreme, real_comparison, real_function, real_whole
  public :: whole_sum, whole_sum_go_on, whole_product, whole_product_wide, whole_comparison, whole_comparison_go_on, &
            bits_together, shift, move, choice, choice_of_numbers, real_from_whole, whole_from_real
  public :: load_memory, store_memory, load_constant, special_number
  public :: read_attribute, write_attribute, interpolate, sample_image
  public :: branch_to, open_region, close_region, leave_program, pause
  public :: when_less, when_equal, when_less_equal, when_greater, when_not_equal, when_greater_equal
  public :: f_root_of_reciprocal, f_reciprocal, f_root
  public :: s_thread, s_group
  public :: to_nearest, downward, upward, to_zero

  integer, parameter :: nv_bytes = 16                ! of an instruction
  integer, parameter :: no_register = 255            ! reads as zero, and what is written there is gone
  integer, parameter :: always = 7                   ! this predicate is always true
  integer, parameter :: no_barrier = 7, all_barriers = 63, every_predicate = 127

  integer, parameter :: n_nothing = 0, n_register = 1, n_number = 2

  ! For real numbers, if none of the two is no number. when_not_equal is also true if one of them is none
  integer, parameter :: when_less = 1, when_equal = 2, when_less_equal = 3, when_greater = 4, when_not_equal = 5, &
                        when_greater_equal = 6

  integer, parameter :: f_reciprocal = 4, f_root_of_reciprocal = 5, f_root = 8            ! approximate functions
  integer, parameter :: s_thread = 33, s_group = 37  ! special registers: number in the group, number of the group, for x, y, z
  integer, parameter :: to_nearest = 0, downward = 1, upward = 2, to_zero = 3

  type :: nv_operand
    integer :: kind = n_nothing
    integer :: register = no_register
    logical :: is_negated = .false., is_absolute = .false.
    integer(int64) :: n = 0                          ! n_number: its 32 bits
  end type nv_operand

  type :: nv_instruction
    integer(int64) :: low = 0, high = 0              ! all fields but those below
    integer :: guard = always                        ! predicate without which nothing happens
    logical :: guard_is_opposite = .false.
    integer :: target = 0                            ! label of a jump
    ! What the calculation of waiting times has to know
    integer :: to = no_register, to_count = 0        ! registers that it writes
    integer :: from(4) = no_register, from_count(4) = 0                ! and reads
    integer :: p_to = 0, p_from = 0                  ! predicates, one bit for each
    logical :: is_open_ended = .false.               ! nobody knows when it ends, so it opens a barrier
    logical :: jumps = .false.
    ! And its result
    integer :: clocks = 1                            ! until the next instruction
    integer :: for_result = no_barrier, for_sources = no_barrier       ! barriers that it opens
    integer :: waits = 0                             ! for these barriers, one bit for each
  end type nv_instruction

contains

  ! ------ Operands

  function nothing() result(o)
    type(nv_operand) :: o
    o%kind = n_nothing
  end function nothing

  function register(n) result(o)
    integer, intent(in) :: n
    type(nv_operand) :: o
    o%kind = n_register
    o%register = n
  end function register

  function number(n) result(o)                       ! one in each instruction
    integer(int64), intent(in) :: n
    type(nv_operand) :: o
    o%kind = n_number
    o%n = iand(n, int(z'ffffffff', int64))
  end function number

  function negated(x) result(o)                      ! for real and whole numbers. Of bits: all exchanged
    type(nv_operand), intent(in) :: x
    type(nv_operand) :: o
    o = x
    o%is_negated = .not. x%is_negated
  end function negated

  function absolute(x) result(o)
    type(nv_operand), intent(in) :: x
    type(nv_operand) :: o
    o = x
    o%is_negated = .false.
    o%is_absolute = .true.
  end function absolute

  ! ------ Real numbers with 32 bits. They keep numbers below the normal ones

  function real_sum(to, x, y) result(i)
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x, y             ! x is a register
    type(nv_instruction) :: i
    if (y%kind == n_register) then
      i = calculation(33, to, x, y, nothing())
    else
      i = calculation(33, to, x, register(no_register), y)
    end if
  end function real_sum

  function real_product(to, x, y, direction) result(i)
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x, y             ! x is a register
    integer, intent(in), optional :: direction       ! of rounding
    type(nv_instruction) :: i
    i = calculation(32, to, x, y, register(no_register))
    call put(i, 84, 3, 4)                            ! not divided by a power of two
    if (present(direction)) call put(i, 78, 2, direction)
  end function real_product

  function real_fused(to, x, y, z) result(i)         ! x*y + z, rounded once. x is a register, and y or z
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x, y, z
    type(nv_instruction) :: i
    i = calculation(35, to, x, y, z)
  end function real_fused

  function real_extreme(to, x, y, is_smaller) result(i)                ! a number wins against one that is none
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x, y             ! x is a register
    logical, intent(in) :: is_smaller
    type(nv_instruction) :: i
    i = calculation(9, to, x, y, nothing())
    call put_source_predicate(i, 87, always, .not. is_smaller)
  end function real_extreme

  function real_comparison(to, x, y, condition) result(i)
    integer, intent(in) :: to, condition             ! to: a predicate
    type(nv_operand), intent(in) :: x, y             ! x is a register
    type(nv_instruction) :: i
    i = calculation(11, no_register, x, y, nothing())
    call put(i, 76, 4, condition)
    if (condition == when_not_equal) call put(i, 76, 4, condition + 8)
    call put_predicate(i, 81, to)
    call put_predicate(i, 84, always)
    call put_source_predicate(i, 87, always, .false.)
  end function real_comparison

  function real_function(to, x, which) result(i)     ! the last bits are not exact
    integer, intent(in) :: to, which
    type(nv_operand), intent(in) :: x
    type(nv_instruction) :: i
    i = calculation(264, to, nothing(), x, nothing())
    i%is_open_ended = .true.
    call put(i, 74, 6, which)
  end function real_function

  function real_whole(to, x, direction) result(i)    ! a real number without a fraction
    integer, intent(in) :: to, direction
    type(nv_operand), intent(in) :: x
    type(nv_instruction) :: i
    i = calculation(263, to, nothing(), x, nothing())
    i%is_open_ended = .true.
    call put(i, 78, 2, direction)
    call put(i, 75, 2, 2)
    call put(i, 84, 2, 2)
  end function real_whole

  ! ------ Whole numbers

  function whole_sum(to, x, y, z, carry) result(i)   ! the first and the third are registers. One of x and y is not negated
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x, y, z
    integer, intent(in), optional :: carry           ! predicate for bit 32 of the sum of two
    type(nv_instruction) :: i
    i = calculation(16, to, x, y, z)
    call put_source_predicate(i, 77, always, .true.)
    call put_source_predicate(i, 87, always, .true.)
    call put_predicate(i, 84, always)
    if (present(carry)) then
      call put_predicate(i, 81, carry)
    else
      call put_predicate(i, 81, always)
    end if
  end function whole_sum

  function whole_sum_go_on(to, x, y, carry) result(i)                  ! the upper half. Negated: all bits exchanged
    integer, intent(in) :: to, carry
    type(nv_operand), intent(in) :: x, y
    type(nv_instruction) :: i
    i = calculation(16, to, x, y, register(no_register))
    call put(i, 74, 1, 1)
    call put_source_predicate(i, 77, always, .true.)
    call put_source_predicate(i, 87, carry, .false.)
    call put_predicate(i, 81, always)
    call put_predicate(i, 84, always)
  end function whole_sum_go_on

  function whole_product(to, x, y, z) result(i)      ! x*y + z, the lowest 32 bits. x is a register, and y or z
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x, y, z
    type(nv_instruction) :: i
    i = calculation(36, to, x, y, z)
    call put_predicate(i, 81, always)
  end function whole_product

  function whole_product_wide(to, x, y) result(i)    ! without signs, into two registers
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x, y
    type(nv_instruction) :: i
    i = calculation(37, to, x, y, register(no_register))
    i%to_count = 2
    i%from_count(3) = 0
    call put_predicate(i, 81, always)
  end function whole_product_wide

  function whole_comparison(to, x, y, condition, has_sign) result(i)
    integer, intent(in) :: to, condition             ! to: a predicate
    type(nv_operand), intent(in) :: x, y             ! x is a register
    logical, intent(in) :: has_sign
    type(nv_instruction) :: i
    i = calculation(12, no_register, x, y, nothing())
    if (has_sign) call put(i, 73, 1, 1)
    call put(i, 76, 3, condition)
    call put_source_predicate(i, 68, always, .false.)
    call put_source_predicate(i, 87, always, .false.)
    call put_predicate(i, 81, to)
    call put_predicate(i, 84, always)
  end function whole_comparison

  ! The upper halves of numbers with 64 bits, after the lower halves were compared with the same condition without signs
  function whole_comparison_go_on(to, x, y, condition, has_sign, lower) result(i)
    integer, intent(in) :: to, condition, lower      ! two predicates
    type(nv_operand), intent(in) :: x, y
    logical, intent(in) :: has_sign
    type(nv_instruction) :: i
    i = whole_comparison(to, x, y, condition, has_sign)
    i%high = iand(i%high, not(ishft(15_int64, 4)))
    call put(i, 72, 1, 1)
    call put_source_predicate(i, 68, lower, .false.)
  end function whole_comparison_go_on

  function bits_together(to, x, y, table) result(i)  ! table: result for each of the eight cases, x is 240, y 204
    integer, intent(in) :: to, table
    type(nv_operand), intent(in) :: x, y             ! x is a register
    type(nv_instruction) :: i
    i = calculation(18, to, x, y, register(no_register))
    call put(i, 72, 8, table)
    call put_predicate(i, 81, always)
    call put_source_predicate(i, 87, always, .true.)
  end function bits_together

  ! 32 bits of a number with 64 after a shift. low, high: its halves
  function shift(to, low, by, high, is_right, has_sign, wide, upper) result(i)
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: low, by, high    ! low and high are registers
    logical, intent(in) :: is_right, has_sign        ! has_sign: for the bits that come from above
    logical, intent(in) :: wide, upper               ! the distance can reach 63, the upper half is wanted
    type(nv_instruction) :: i
    i = calculation(25, to, low, by, high)
    if (.not. has_sign) call put(i, 73, 1, 1)
    if (.not. wide) call put(i, 74, 1, 1)
    call put(i, 75, 1, 1)                            ! only the lowest bits of the distance count
    if (is_right) call put(i, 76, 1, 1)
    if (upper) call put(i, 80, 1, 1)
  end function shift

  ! ------ Moving and converting

  function move(to, x) result(i)
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x
    type(nv_instruction) :: i
    i = calculation(2, to, nothing(), x, nothing())
    call put(i, 72, 4, 15)
  end function move

  function choice(to, x, y, condition, is_opposite) result(i)          ! x if the predicate is true. x is a register
    integer, intent(in) :: to, condition
    logical, intent(in) :: is_opposite               ! if it is false
    type(nv_operand), intent(in) :: x, y
    type(nv_instruction) :: i
    i = calculation(7, to, x, y, nothing())
    call put_source_predicate(i, 87, condition, is_opposite)
  end function choice

  function choice_of_numbers(to, condition, is_opposite) result(i)     ! 1 if the predicate is true, otherwise 0
    integer, intent(in) :: to, condition
    logical, intent(in) :: is_opposite               ! the other way round
    type(nv_instruction) :: i
    i = calculation(7, to, register(no_register), number(1_int64), nothing())
    call put_source_predicate(i, 87, condition, .not. is_opposite)
  end function choice_of_numbers

  function real_from_whole(to, x, has_sign) result(i)
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x
    logical, intent(in) :: has_sign
    type(nv_instruction) :: i
    i = calculation(262, to, nothing(), x, nothing())
    i%is_open_ended = .true.
    if (has_sign) call put(i, 74, 1, 1)
    call put(i, 75, 2, 2)
    call put(i, 84, 2, 2)
  end function real_from_whole

  function whole_from_real(to, x, has_sign) result(i)                  ! without the fraction
    integer, intent(in) :: to
    type(nv_operand), intent(in) :: x
    logical, intent(in) :: has_sign
    type(nv_instruction) :: i
    i = calculation(261, to, nothing(), x, nothing())
    i%is_open_ended = .true.
    if (has_sign) call put(i, 72, 1, 1)
    call put(i, 75, 2, 2)
    call put(i, 78, 2, to_zero)
    call put(i, 84, 2, 2)
  end function whole_from_real

  ! ------ Memory. An address stands in two registers, the first one has an even number

  function load_memory(to, address, offset, bytes) result(i)
    integer, intent(in) :: to, address, offset, bytes                  ! bytes: 4 or 8
    type(nv_instruction) :: i
    call put(i, 0, 12, 2433)
    call put(i, 16, 8, to)
    call put_address(i, address, offset, 32)
    call put(i, 73, 3, 3 + bytes/4)
    call put_predicate(i, 81, always)
    i%to = to
    i%to_count = bytes/4
  end function load_memory

  function store_memory(from, address, offset, bytes) result(i)
    integer, intent(in) :: from, address, offset, bytes
    type(nv_instruction) :: i
    call put(i, 0, 12, 2438)
    call put(i, 32, 8, from)
    call put_address(i, address, offset, 64)
    call put(i, 73, 3, 3 + bytes/4)
    i%from(2) = from
    i%from_count(2) = bytes/4
    if (from == no_register) i%from_count(2) = 0
  end function store_memory

  subroutine put_address(i, address, offset, base)   ! base: bit of the register that all threads share
    type(nv_instruction), intent(inout) :: i
    integer, intent(in) :: address, offset, base
    call put(i, 24, 8, address)
    call put(i, 90, 1, 1)                            ! 64 bits
    call put(i, base, 8, no_register)
    call put(i, 72, 1, 1)
    call put(i, 91, 1, 1)
    call put(i, 40, 24, offset)
    call put(i, 84, 3, 1)                            ! stays in the cache as usual
    i%from(1) = address
    i%from_count(1) = 2
    i%is_open_ended = .true.
  end subroutine put_address

  function load_constant(to, table, byte, bytes) result(i)             ! calculations cannot name a constant themselves
    integer, intent(in) :: to, table, byte, bytes    ! bytes: 4 or 8
    type(nv_instruction) :: i
    call put(i, 0, 12, 2946)
    call put(i, 16, 8, to)
    call put(i, 24, 8, no_register)
    call put(i, 38, 16, byte)
    call put(i, 54, 5, table)
    call put(i, 73, 3, 3 + bytes/4)
    i%to = to
    i%to_count = bytes/4
    i%is_open_ended = .true.
  end function load_constant

  function special_number(to, which) result(i)
    integer, intent(in) :: to, which
    type(nv_instruction) :: i
    call put(i, 0, 12, 2329)
    call put(i, 16, 8, to)
    call put(i, 72, 8, which)
    i%to = to
    i%to_count = 1
    i%is_open_ended = .true.
  end function special_number

  ! ------ Stages of a picture. byte: place among the attributes of a corner

  function read_attribute(to, byte) result(i)        ! of the corner that this thread calculates
    integer, intent(in) :: to, byte
    type(nv_instruction) :: i
    call put(i, 0, 12, 801)
    call put(i, 16, 8, to)
    call put(i, 24, 8, no_register)
    call put(i, 32, 8, no_register)
    call put(i, 40, 10, byte)
    i%to = to
    i%to_count = 1
    i%is_open_ended = .true.
  end function read_attribute

  function write_attribute(from, byte) result(i)
    integer, intent(in) :: from, byte
    type(nv_instruction) :: i
    call put(i, 0, 12, 802)
    call put(i, 24, 8, no_register)
    call put(i, 32, 8, from)
    call put(i, 40, 10, byte)
    call put(i, 64, 8, no_register)
    i%from(1) = from
    if (from /= no_register) i%from_count(1) = 1
    i%is_open_ended = .true.
  end function write_attribute

  ! An attribute at the middle of a point, linear on the screen. is_flat: that of one corner for the whole triangle
  function interpolate(to, byte, is_flat) result(i)
    integer, intent(in) :: to, byte
    logical, intent(in) :: is_flat
    type(nv_instruction) :: i
    call put(i, 0, 12, 806)
    call put(i, 16, 8, to)
    call put(i, 32, 8, no_register)
    call put(i, 64, 8, byte/4)
    if (is_flat) call put(i, 78, 2, 1)
    call put_predicate(i, 81, always)
    i%to = to
    i%to_count = 1
    i%is_open_ended = .true.
  end function interpolate

  ! Four numbers of an image with two directions. place: two registers, handle: one. The card finds the level itself
  function sample_image(to, place, handle) result(i)
    integer, intent(in) :: to, place, handle
    type(nv_instruction) :: i
    call put(i, 0, 12, 3425)
    call put(i, 16, 8, to)
    call put(i, 24, 8, place)
    call put(i, 32, 8, handle)
    call put(i, 40, 8, no_register)
    call put(i, 48, 8, no_register)
    call put(i, 61, 3, 1)                            ! two directions
    call put(i, 64, 8, to + 2)
    call put(i, 72, 4, 15)                           ! all four numbers
    call put_predicate(i, 81, always)
    call put(i, 84, 3, 1)                            ! stays in the cache as usual
    call put(i, 91, 1, 1)
    i%to = to
    i%to_count = 4
    i%from(1:2) = [place, handle]
    i%from_count(1:2) = [2, 1]
    i%is_open_ended = .true.
  end function sample_image

  ! ------ Order

  function branch_to(label) result(i)
    integer, intent(in) :: label
    type(nv_instruction) :: i
    call put(i, 0, 12, 2375)
    call put_source_predicate(i, 87, always, .false.)
    i%target = label
    i%jumps = .true.
  end function branch_to

  ! Threads that part in a region wait at its end for each other. label: the instruction that closes it
  function open_region(region, label) result(i)
    integer, intent(in) :: region, label
    type(nv_instruction) :: i
    call put(i, 0, 12, 2373)
    call put(i, 16, 4, region)
    call put_source_predicate(i, 87, always, .false.)
    i%target = label
  end function open_region

  function close_region(region) result(i)
    integer, intent(in) :: region
    type(nv_instruction) :: i
    call put(i, 0, 12, 2369)
    call put(i, 16, 4, region)
    call put_source_predicate(i, 87, always, .false.)
    i%jumps = .true.
  end function close_region

  function leave_program() result(i)
    type(nv_instruction) :: i
    call put(i, 0, 12, 2381)
    call put_source_predicate(i, 87, always, .false.)
    i%jumps = .true.
  end function leave_program

  function pause() result(i)
    type(nv_instruction) :: i
    call put(i, 0, 12, 2328)
  end function pause

  function guarded(x, predicate, is_opposite) result(i)
    type(nv_instruction), intent(in) :: x
    integer, intent(in) :: predicate
    logical, intent(in) :: is_opposite
    type(nv_instruction) :: i
    i = x
    i%guard = predicate
    i%guard_is_opposite = is_opposite
    i%p_from = ior(i%p_from, predicate_bit(predicate))
  end function guarded

  ! ------ Fields

  ! The common form: x is a register, and one of y and z can be a number
  function calculation(code, to, x, y, z) result(i)
    integer, intent(in) :: code, to
    type(nv_operand), intent(in) :: x, y, z
    type(nv_instruction) :: i
    integer :: form
    call put(i, 0, 9, code)
    call put(i, 16, 8, to)
    i%to = to
    if (to /= no_register) i%to_count = 1
    if (x%kind /= n_nothing) call put_register(i, 1, x, 24, 73, 72)
    form = 1
    if (z%kind == n_number) then
      form = 2
      i%low = ior(i%low, ishft(z%n, 32))
      call put_register(i, 2, y, 64, 74, 75)
    else
      if (z%kind == n_register) call put_register(i, 3, z, 64, 74, 75)
      if (y%kind == n_register) call put_register(i, 2, y, 32, 62, 63)
      if (y%kind == n_number) form = 4
      if (y%kind == n_number) i%low = ior(i%low, ishft(y%n, 32))
    end if
    call put(i, 9, 3, form)
  end function calculation

  subroutine put_register(i, place, o, first, absolute_bit, negated_bit)
    type(nv_instruction), intent(inout) :: i
    integer, intent(in) :: place, first, absolute_bit, negated_bit
    type(nv_operand), intent(in) :: o
    call put(i, first, 8, o%register)
    if (o%is_absolute) call put(i, absolute_bit, 1, 1)
    if (o%is_negated) call put(i, negated_bit, 1, 1)
    i%from(place) = o%register
    if (o%register /= no_register) i%from_count(place) = 1
  end subroutine put_register

  subroutine put_predicate(i, first, p)              ! that it writes. always: nowhere
    type(nv_instruction), intent(inout) :: i
    integer, intent(in) :: first, p
    call put(i, first, 3, p)
    i%p_to = ior(i%p_to, predicate_bit(p))
  end subroutine put_predicate

  subroutine put_source_predicate(i, first, p, is_opposite)
    type(nv_instruction), intent(inout) :: i
    integer, intent(in) :: first, p
    logical, intent(in) :: is_opposite
    call put(i, first, 3, p)
    if (is_opposite) call put(i, first + 3, 1, 1)
    i%p_from = ior(i%p_from, predicate_bit(p))
  end subroutine put_source_predicate

  function predicate_bit(p) result(bit)
    integer, intent(in) :: p
    integer :: bit
    bit = 0
    if (p /= always) bit = ishft(1, p)
  end function predicate_bit

  subroutine put(i, first, bits, value)              ! the lowest bits of value
    type(nv_instruction), intent(inout) :: i
    integer, intent(in) :: first, bits, value
    integer(int64) :: n
    n = iand(int(value, int64), ishft(1_int64, bits) - 1)
    if (first >= 64) then
      i%high = ior(i%high, ishft(n, first - 64))
    else
      i%low = ior(i%low, ishft(n, first))
      if (first + bits > 64) i%high = ior(i%high, ishft(n, first - 64))
    end if
  end subroutine put

  ! distance: from the next instruction to the target, in instructions
  subroutine encode_instruction(x, distance, low, high)
    type(nv_instruction), intent(in) :: x
    integer, intent(in) :: distance
    integer(int64), intent(out) :: low, high         ! bytes 0 to 7, bytes 8 to 15
    type(nv_instruction) :: i
    integer, parameter :: region_code = 2373
    integer(int64) :: words
    i = x
    call put(i, 12, 3, x%guard)
    if (x%guard_is_opposite) call put(i, 15, 1, 1)
    call put(i, 105, 4, x%clocks)
    call put(i, 110, 3, x%for_result)
    call put(i, 113, 3, x%for_sources)
    call put(i, 116, 6, x%waits)
    if (x%target > 0) then
      words = 4*int(distance, int64)
      if (iand(x%low, 4095_int64) == region_code) then
        call put(i, 34, 30, int(words))
      else                                           ! the lowest 8 bits stand alone
        call put(i, 16, 8, int(words))
        words = shifta(words, 8)
        i%low = ior(i%low, ishft(words, 34))
        i%high = ior(i%high, iand(ishft(words, -30), ishft(1_int64, 18) - 1))
      end if
    end if
    low = i%low
    high = i%high
  end subroutine encode_instruction

end module nv_instructions
