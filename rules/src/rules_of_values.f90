!> Simpler forms of the operations with values. Of several rules that fit, the first one counts. Operands are simple already,
!> constants stand second where the order is free, and an operation with constants only never gets here
module rules_of_values
  use rule_language
  use words_of_rules
  implicit none
  private
  public :: rules_for_values

contains

  function rules_for_values() result(rules)
    type(rule), allocatable :: rules(:)
    type(term) :: x, y, z, a, b, r, to, from, old, int32, int64, p, wide, scaled
    x = value('x')
    y = value('y')
    z = value('z')
    a = number('a')
    b = number('b')
    r = code('r')                                    ! any comparison
    to = type_name('to')                             ! of the result
    from = type_name('from')                         ! of the operands of a comparison or conversion
    old = type_name('old')                           ! the same of the operation within
    int32 = type_name('t_i32')
    int64 = type_name('t_i64')
    p = log2(a)

    ! Numbers go to the end of a sum, where the address of a load can take them
    rules = [ &
            x - a .to. x + (-a) .when. whole(to) .and. calm(a), &
            x - x .to. 0 .when. whole(to), &
            (x + y) - y .to. x .when. long(to) .and. .not. constant(y), &
            (x + y) - (x + z) .to. y - z .when. long(to), &
            (x + a) - y .to. (x - y) + a .when. whole(to) .and. .not. constant(y), &
            x - (y + a) .to. (x - y) + (-a) .when. whole(to) .and. calm(a) .and. .not. constant(x), &
            x - (a - z) .to. (x + z) + (-a) .when. long(to) .and. calm(a) .and. .not. constant(x), &
            x + 0 .to. x .when. whole(to), &
            (x + a) + b .to. x + (a + b) .when. whole(to) .and. calm(a) .and. calm(b), &
            x + a .to. moved_place(x, a) .when. whole(to) .and. is_place(x, a), &
            (a - z) + b .to. (a + b) - z .when. long(to) .and. calm(a) .and. calm(b), &
            (x + a) + y .to. (x + y) + a .when. whole(to) .and. .not. constant(y), &
            (a - z) + y .to. (y - z) + a .when. long(to) .and. calm(a) .and. .not. constant(y)]
    ! Products and quotients
    rules = [rules, &
            x*one(to) .to. x, &
            x*0 .to. 0 .when. whole(to), &
            (x*a)*b .to. x*(a*b) .when. whole(to) .and. short(a) .and. short(b), &
            (x + a)*b .to. x*b + a*b .when. whole(to) .and. short(a) .and. short(b), &
            (a - x)*b .to. a*b - x*b .when. long(to) .and. short(a) .and. short(b), &
            x/one(to) .to. x, &
            x/a .to. x*inverse(a, to) .when. is_real(to) .and. has_inverse(a, to), &
            x/(-1) .to. -x .when. whole(to) .and. is_signed(to), &
            mod(x, -1) .to. 0 .when. whole(to) .and. is_signed(to), &
            mod(x, a) .to. iand(x, a - 1) .when. whole(to) .and. has_one_bit(a, to) .and. never_negative(x, to), &
            mod(x, a) .to. x - (x/a)*a .when. whole(to) .and. divides_quickly(a, to)]
    ! x/a without a division (Granlund and Montgomery 1994): multiplied by a little more than 2**(31 + p)/a where a <= 2**p.
    ! A quotient is rounded to 0, so negative numbers get a - 1 more before a shift and 1 more behind it
    wide = of_type(convert(x, int32), int64)
    scaled = shiftr(wide*factor_for(a), p + 31)
    rules = [rules, &
            x/a .to. shiftr(x, p) .when. whole(to) .and. has_one_bit(a, to) .and. never_negative(x, to), &
            x/a .to. shiftr(x + of_type(shiftr(of_type(shiftr(x, p - 1), to), bits(to) - p), unsigned(to)), p) .when. &
                     whole(to) .and. bytes(to) >= 4 .and. has_one_bit(a, to), &
            x/a .to. convert(of_type(scaled, int64), int64) .when. &
                     whole(to) .and. divides_quickly(a, to) .and. never_negative(x, to), &
            x/a .to. convert(of_type(scaled - shiftr(wide, 63), int64), int64) .when. whole(to) .and. divides_quickly(a, to)]
    ! Bits
    rules = [rules, &
            iand(x, 0) .to. 0, &
            iand(x, a) .to. x .when. covers(a, x), &
            iand(iand(x, a), b) .to. iand(x, iand(a, b)), &
            ior(x, 0) .to. x, &
            ieor(x, 0) .to. x, &
            ieor(compare(r, x, y, old), 1) .to. compare(opposite(r), x, y, old) .when. whole(old), &
            shiftl(x, 0) .to. x, &
            shiftl(x, a) .to. x*2**a .when. a > 0 .and. a < 31 .and. bytes(to) >= 4, &
            shiftr(x, 0) .to. x]
    ! Comparisons
    rules = [rules, &
            compare(r, x, x, from) .to. if_equal(r) .when. whole(from), &
            (compare(r, x, y, old) /= 0) .to. compare(r, x, y, old) .when. whole(from), &
            (compare(r, x, y, old) == 0) .to. compare(opposite(r), x, y, old) .when. whole(from) .and. whole(old), &
            compare(r, convert(x, int32), a, int64) .to. compare(r, x, a, int32) .when. short(a), &
            compare(r, x, a, from) .to. result_of(r, x, a, from) .when. has_result(r, x, a, from)]
    ! Choices. Lanes know .and. and .or. of truths
    rules = [rules, &
            choose(x, x, z) .to. x, &
            choose(x, y, a) .to. x .when. a /= 0, &
            choose(x, y, a) .to. y, &
            choose(x, as_term(0), z) .to. iand(z, x) .when. truth(z, to) .and. truth(x, to), &
            choose(as_term(1), y, z) .to. ior(z, y) .when. truth(z, to) .and. truth(y, to)]
    ! Conversions. A register holds 8 and 16 bits as 32, and the upper half of a register with 32 bits has no meaning. A sum of
    ! numbers with sign stays in its range
    rules = [rules, &
            convert(x, from) .to. x .when. same_register(from, to), &
            convert(convert(x, old), from) .to. convert(x, old) .when. whole(to) .and. whole(from) .and. whole(old) .and. &
                                                                       bytes(from) >= bytes(to), &
            convert(x, from) .to. convert(x, int32) .when. whole(to) .and. whole(from) .and. bytes(to) == 8 .and. bytes(from) < 4, &
            convert(of_type(x + a, int32), int32) .to. convert(x, int32) + a .when. long(to) .and. a >= -65536 .and. a <= 65536, &
            bits_as(a, from) .to. a, &
            bits_as(bits_as(x, to), from) .to. x]
  end function rules_for_values

end module rules_of_values
