!> The words of the rules beside Fortran's operators. Each question and each calculation is a function of value_facts.f90,
!> ir.f90 or values.f90
module words_of_rules
  use rule_language
  implicit none
  private
  public :: compare, opposite, if_equal, convert, bits_as, choose, moved_place
  public :: log2, factor_for, inverse, one, bits, unsigned
  public :: whole, long, is_real, is_signed, bytes, same_register, calm, short, has_one_bit, divides_quickly, has_inverse, covers, &
            never_negative, constant, is_place, truth, has_result, result_of

contains

  ! ------ Operations of the program

  function compare(r, x, y, type) result(t)          ! r: any of the six comparisons. type: of x and y
    type(term), intent(in) :: r, x, y, type
    type(term) :: t
    t = between(operation('compare', [r, x, y]), type)
  end function compare

  function convert(x, from) result(t)
    type(term), intent(in) :: x, from
    type(term) :: t
    t = between(operation('o_convert', [x]), from)
  end function convert

  function bits_as(x, from) result(t)                ! the same bits with another type
    type(term), intent(in) :: x, from
    type(term) :: t
    t = between(operation('c_bits', [x]), from)
  end function bits_as

  function choose(x, y, z) result(t)                 ! x if z is not 0, otherwise y
    type(term), intent(in) :: x, y, z
    type(term) :: t
    t = operation('c_select', [x, y, z])
  end function choose

  function moved_place(x, a) result(t)               ! the variable or parameter x, a bytes further
    type(term), intent(in) :: x, a
    type(term) :: t
    t = operation('moved_place', [x, a])
  end function moved_place

  ! ------ Numbers

  function opposite(r) result(t)                     ! a comparison that holds when r does not
    type(term), intent(in) :: r
    type(term) :: t
    t = calculate_by('opposite', [r])
  end function opposite

  function if_equal(r) result(t)                     ! 1 if the comparison r holds for equal numbers
    type(term), intent(in) :: r
    type(term) :: t
    t = calculate_by('holds_for_equal', [r])
  end function if_equal

  function result_of(r, x, a, type) result(t)        ! of the comparison r
    type(term), intent(in) :: r, x, a, type
    type(term) :: t
    t = calculate_by('result_of', [r, x, a, type])
  end function result_of

  function log2(a) result(t)                         ! the smallest p with a <= 2**p
    type(term), intent(in) :: a
    type(term) :: t
    t = calculate_by('power_for', [a])
  end function log2

  function factor_for(a) result(t)                   ! 2**(31 + log2(a))/a + 1
    type(term), intent(in) :: a
    type(term) :: t
    t = calculate_by('factor_for', [a])
  end function factor_for

  function inverse(a, type) result(t)                ! 1/a
    type(term), intent(in) :: a, type
    type(term) :: t
    t = calculate_by('inverse_of', [a, type])
  end function inverse

  function one(type) result(t)
    type(term), intent(in) :: type
    type(term) :: t
    t = calculate_by('one_of', [type])
  end function one

  function bits(type) result(t)                      ! how many
    type(term), intent(in) :: type
    type(term) :: t
    t = calculate_by('bits_of', [type])
  end function bits

  function bytes(type) result(t)
    type(term), intent(in) :: type
    type(term) :: t
    t = calculate_by('type_bytes', [type])
  end function bytes

  function unsigned(type) result(t)                  ! the type without sign and as many bits
    type(term), intent(in) :: type
    type(term) :: t
    t = calculate_by('unsigned', [type])
  end function unsigned

  ! ------ Questions

  function whole(type) result(t)                     ! a whole number
    type(term), intent(in) :: type
    type(term) :: t
    t = fact('type_is_whole', [type])
  end function whole

  function long(type) result(t)                      ! a whole number with 64 bits
    type(term), intent(in) :: type
    type(term) :: t
    t = fact('type_is_long', [type])
  end function long

  function is_real(type) result(t)
    type(term), intent(in) :: type
    type(term) :: t
    t = fact('type_is_real', [type])
  end function is_real

  function is_signed(type) result(t)
    type(term), intent(in) :: type
    type(term) :: t
    t = fact('type_is_signed', [type])
  end function is_signed

  function same_register(from, to) result(t)         ! a register holds both types the same way
    type(term), intent(in) :: from, to
    type(term) :: t
    t = fact('same_register', [from, to])
  end function same_register

  function calm(a) result(t)                         ! sums of two such numbers stay in 64 bits
    type(term), intent(in) :: a
    type(term) :: t
    t = fact('is_calm', [a])
  end function calm

  function short(a) result(t)                        ! 32 bits hold it
    type(term), intent(in) :: a
    type(term) :: t
    t = fact('is_short', [a])
  end function short

  function has_one_bit(a, type) result(t)            ! and is greater than 1
    type(term), intent(in) :: a, type
    type(term) :: t
    t = fact('has_one_bit', [a, type])
  end function has_one_bit

  function divides_quickly(a, type) result(t)        ! x/a needs no division
    type(term), intent(in) :: a, type
    type(term) :: t
    t = fact('divides_quickly', [a, type])
  end function divides_quickly

  function has_inverse(a, type) result(t)            ! x*inverse(a) is x/a
    type(term), intent(in) :: a, type
    type(term) :: t
    t = fact('has_inverse', [a, type])
  end function has_inverse

  function covers(a, x) result(t)                    ! x has no other bits than a
    type(term), intent(in) :: a, x
    type(term) :: t
    t = fact('covers', [a, x])
  end function covers

  function never_negative(x, type) result(t)          ! as a number of this type
    type(term), intent(in) :: x, type
    type(term) :: t
    t = fact('never_negative', [x, type])
  end function never_negative

  function has_result(r, x, a, type) result(t)       ! all numbers that x can be compare the same way
    type(term), intent(in) :: r, x, a, type
    type(term) :: t
    t = fact('has_result', [r, x, a, type])
  end function has_result

  function constant(x) result(t)
    type(term), intent(in) :: x
    type(term) :: t
    t = fact('is_constant', [x])
  end function constant

  function is_place(x, a) result(t)                  ! x is a variable or parameter, and the distance a fits
    type(term), intent(in) :: x, a
    type(term) :: t
    t = fact('is_place', [x, a])
  end function is_place

  function truth(x, type) result(t)                  ! x is 0 or 1 and has the type
    type(term), intent(in) :: x, type
    type(term) :: t
    t = fact('is_truth', [x, type])
  end function truth

end module words_of_rules
