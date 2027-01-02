! Simpler forms of the operations with values. Written by rules/write_rules.sh, not by hand
module simpler_values
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_is_real, type_is_signed, type_bytes, t_i32, t_i64, o_constant, o_add, o_subtract, o_multiply, o_divide, &
                o_remainder, o_and, o_or, o_xor, o_shift_left, o_shift_right, o_negate, o_equal, o_not_equal, o_less, &
                o_less_equal, o_greater, o_greater_equal, o_convert
  use values, only: code_of, type_of, x_of, y_of, z_of, a_of, n_of, is_constant, is_short, c_bits, c_select
  use value_facts, only: new_value, new_number, moved_place, type_is_whole, type_is_long, same_register, is_calm, has_one_bit, &
                divides_quickly, has_inverse, covers, never_negative, has_result, result_of, is_place, is_truth, is_comparison, &
                opposite, holds_for_equal, power_for, factor_for, inverse_of, one_of, bits_of, unsigned
  implicit none
  private
  public :: find_simpler

contains

  subroutine find_simpler(v, w)                      ! w = v: no rule fits
    integer, intent(in) :: v
    integer, intent(out) :: w
    w = v
    select case (code_of(v))
    case (o_subtract)
      call rules_for_subtract(v, w)
    case (o_add)
      call rules_for_add(v, w)
    case (o_multiply)
      call rules_for_multiply(v, w)
    case (o_divide)
      call rules_for_divide(v, w)
    case (o_remainder)
      call rules_for_remainder(v, w)
    case (o_and)
      call rules_for_and(v, w)
    case (o_or)
      call rules_for_or(v, w)
    case (o_xor)
      call rules_for_xor(v, w)
    case (o_shift_left)
      call rules_for_shift_left(v, w)
    case (o_shift_right)
      call rules_for_shift_right(v, w)
    case (o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal)
      call rules_for_compare(v, w)
    case (c_select)
      call rules_for_select(v, w)
    case (o_convert)
      call rules_for_convert(v, w)
    case (c_bits)
      call rules_for_bits(v, w)
    end select
  end subroutine find_simpler

  subroutine rules_for_subtract(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: type, p2, m1, p1, p12, p11, p21, p22, m2
    integer(int64) :: n2, n22, n21
    type = type_of(v)
    if (type_is_whole(type)) then
      p2 = y_of(v)
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (is_calm(n2)) then
          m1 = new_number(type, -n2, v)
          p1 = x_of(v)
          w = new_value(o_add, type, p1, m1, 0, 0, v)
          return
        end if
      end if
      p1 = x_of(v)
      if (p1 == p2) then
        w = new_number(type, 0_int64, v)
        return
      end if
    end if
    if (type_is_long(type)) then
      p1 = x_of(v)
      if (code_of(p1) == o_add) then
        p12 = y_of(p1)
        if (.not. is_constant(p12)) then
          p2 = y_of(v)
          if (p12 == p2) then
            p11 = x_of(p1)
            w = p11
            return
          end if
        end if
        p11 = x_of(p1)
        if (.not. is_constant(p11)) then
          p2 = y_of(v)
          if (p11 == p2) then
            w = p12
            return
          end if
        end if
        p2 = y_of(v)
        if (code_of(p2) == o_add) then
          p21 = x_of(p2)
          if (p11 == p21) then
            p22 = y_of(p2)
            w = new_value(o_subtract, type, p12, p22, 0, 0, v)
            return
          end if
          if (p12 == p21) then
            p22 = y_of(p2)
            w = new_value(o_subtract, type, p11, p22, 0, 0, v)
            return
          end if
          p22 = y_of(p2)
          if (p11 == p22) then
            w = new_value(o_subtract, type, p12, p21, 0, 0, v)
            return
          end if
          if (p12 == p22) then
            w = new_value(o_subtract, type, p11, p21, 0, 0, v)
            return
          end if
        end if
      end if
    end if
    if (type_is_whole(type)) then
      p1 = x_of(v)
      if (code_of(p1) == o_add) then
        p12 = y_of(p1)
        if (code_of(p12) == o_constant) then
          p2 = y_of(v)
          if (.not. is_constant(p2)) then
            p11 = x_of(p1)
            m1 = new_value(o_subtract, type, p11, p2, 0, 0, v)
            w = new_value(o_add, type, m1, p12, 0, 0, v)
            return
          end if
        end if
      end if
      p2 = y_of(v)
      if (code_of(p2) == o_add) then
        p22 = y_of(p2)
        if (code_of(p22) == o_constant) then
          n22 = n_of(p22)
          if (is_calm(n22)) then
            if (.not. is_constant(p1)) then
              p21 = x_of(p2)
              m1 = new_value(o_subtract, type, p1, p21, 0, 0, v)
              m2 = new_number(type, -n22, v)
              w = new_value(o_add, type, m1, m2, 0, 0, v)
              return
            end if
          end if
        end if
      end if
    end if
    if (type_is_long(type)) then
      p2 = y_of(v)
      if (code_of(p2) == o_subtract) then
        p21 = x_of(p2)
        if (code_of(p21) == o_constant) then
          n21 = n_of(p21)
          if (is_calm(n21)) then
            p1 = x_of(v)
            if (.not. is_constant(p1)) then
              p22 = y_of(p2)
              m1 = new_value(o_add, type, p1, p22, 0, 0, v)
              m2 = new_number(type, -n21, v)
              w = new_value(o_add, type, m1, m2, 0, 0, v)
              return
            end if
          end if
        end if
      end if
    end if
  end subroutine rules_for_subtract

  subroutine rules_for_add(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: type, p2, p1, p12, m1, p11, p22, p21
    integer(int64) :: n2, n12, n11, n21
    type = type_of(v)
    if (type_is_whole(type)) then
      p2 = y_of(v)
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (n2 == 0_int64) then
          p1 = x_of(v)
          w = p1
          return
        end if
        if (is_calm(n2)) then
          p1 = x_of(v)
          if (code_of(p1) == o_add) then
            p12 = y_of(p1)
            if (code_of(p12) == o_constant) then
              n12 = n_of(p12)
              if (is_calm(n12)) then
                m1 = new_number(type, (n12 + n2), v)
                p11 = x_of(p1)
                w = new_value(o_add, type, p11, m1, 0, 0, v)
                return
              end if
            end if
          end if
        end if
        p1 = x_of(v)
        if (is_place(p1, n2)) then
          w = moved_place(p1, n2, v)
          return
        end if
      end if
    end if
    if (type_is_long(type)) then
      p2 = y_of(v)
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (is_calm(n2)) then
          p1 = x_of(v)
          if (code_of(p1) == o_subtract) then
            p11 = x_of(p1)
            if (code_of(p11) == o_constant) then
              n11 = n_of(p11)
              if (is_calm(n11)) then
                m1 = new_number(type, (n11 + n2), v)
                p12 = y_of(p1)
                w = new_value(o_subtract, type, m1, p12, 0, 0, v)
                return
              end if
            end if
          end if
        end if
      end if
    end if
    if (type_is_whole(type)) then
      p1 = x_of(v)
      if (code_of(p1) == o_add) then
        p12 = y_of(p1)
        if (code_of(p12) == o_constant) then
          p2 = y_of(v)
          if (.not. is_constant(p2)) then
            p11 = x_of(p1)
            m1 = new_value(o_add, type, p11, p2, 0, 0, v)
            w = new_value(o_add, type, m1, p12, 0, 0, v)
            return
          end if
        end if
      end if
      p2 = y_of(v)
      if (code_of(p2) == o_add) then
        p22 = y_of(p2)
        if (code_of(p22) == o_constant) then
          if (.not. is_constant(p1)) then
            p21 = x_of(p2)
            m1 = new_value(o_add, type, p21, p1, 0, 0, v)
            w = new_value(o_add, type, m1, p22, 0, 0, v)
            return
          end if
        end if
      end if
    end if
    if (type_is_long(type)) then
      p1 = x_of(v)
      if (code_of(p1) == o_subtract) then
        p11 = x_of(p1)
        if (code_of(p11) == o_constant) then
          n11 = n_of(p11)
          if (is_calm(n11)) then
            p2 = y_of(v)
            if (.not. is_constant(p2)) then
              p12 = y_of(p1)
              m1 = new_value(o_subtract, type, p2, p12, 0, 0, v)
              w = new_value(o_add, type, m1, p11, 0, 0, v)
              return
            end if
          end if
        end if
      end if
      p2 = y_of(v)
      if (code_of(p2) == o_subtract) then
        p21 = x_of(p2)
        if (code_of(p21) == o_constant) then
          n21 = n_of(p21)
          if (is_calm(n21)) then
            if (.not. is_constant(p1)) then
              p22 = y_of(p2)
              m1 = new_value(o_subtract, type, p1, p22, 0, 0, v)
              w = new_value(o_add, type, m1, p21, 0, 0, v)
              return
            end if
          end if
        end if
      end if
    end if
  end subroutine rules_for_add

  subroutine rules_for_multiply(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p2, type, p1, p12, m1, p11, m2
    integer(int64) :: n2, n12, n11
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      type = type_of(v)
      if (n2 == one_of(type)) then
        p1 = x_of(v)
        w = p1
        return
      end if
    end if
    type = type_of(v)
    if (type_is_whole(type)) then
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (n2 == 0_int64) then
          w = new_number(type, 0_int64, v)
          return
        end if
        if (is_short(n2)) then
          p1 = x_of(v)
          if (code_of(p1) == o_multiply) then
            p12 = y_of(p1)
            if (code_of(p12) == o_constant) then
              n12 = n_of(p12)
              if (is_short(n12)) then
                m1 = new_number(type, (n12 * n2), v)
                p11 = x_of(p1)
                w = new_value(o_multiply, type, p11, m1, 0, 0, v)
                return
              end if
            end if
          end if
          if (code_of(p1) == o_add) then
            p12 = y_of(p1)
            if (code_of(p12) == o_constant) then
              n12 = n_of(p12)
              if (is_short(n12)) then
                p11 = x_of(p1)
                m1 = new_value(o_multiply, type, p11, p2, 0, 0, v)
                m2 = new_number(type, (n12 * n2), v)
                w = new_value(o_add, type, m1, m2, 0, 0, v)
                return
              end if
            end if
          end if
        end if
      end if
    end if
    if (type_is_long(type)) then
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (is_short(n2)) then
          p1 = x_of(v)
          if (code_of(p1) == o_subtract) then
            p11 = x_of(p1)
            if (code_of(p11) == o_constant) then
              n11 = n_of(p11)
              if (is_short(n11)) then
                m1 = new_number(type, (n11 * n2), v)
                p12 = y_of(p1)
                m2 = new_value(o_multiply, type, p12, p2, 0, 0, v)
                w = new_value(o_subtract, type, m1, m2, 0, 0, v)
                return
              end if
            end if
          end if
        end if
      end if
    end if
  end subroutine rules_for_multiply

  subroutine rules_for_divide(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p2, type, p1, m1, m2, m3, m4, m5, m6, m7, m8
    integer(int64) :: n2
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      type = type_of(v)
      if (n2 == one_of(type)) then
        p1 = x_of(v)
        w = p1
        return
      end if
    end if
    type = type_of(v)
    if (type_is_real(type)) then
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (has_inverse(n2, type)) then
          m1 = new_number(type, inverse_of(n2, type), v)
          p1 = x_of(v)
          w = new_value(o_multiply, type, p1, m1, 0, 0, v)
          return
        end if
      end if
    end if
    if (type_is_whole(type)) then
      if (type_is_signed(type)) then
        if (code_of(p2) == o_constant) then
          n2 = n_of(p2)
          if (n2 == -1_int64) then
            p1 = x_of(v)
            w = new_value(o_negate, type, p1, 0, 0, 0, v)
            return
          end if
        end if
      end if
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (has_one_bit(n2, type)) then
          p1 = x_of(v)
          if (never_negative(p1, type)) then
            m1 = new_number(type, power_for(n2), v)
            w = new_value(o_shift_right, type, p1, m1, 0, 0, v)
            return
          end if
        end if
      end if
      if (type_bytes(type) >= 4) then
        if (code_of(p2) == o_constant) then
          n2 = n_of(p2)
          if (has_one_bit(n2, type)) then
            m1 = new_number(type, (power_for(n2) - 1_int64), v)
            p1 = x_of(v)
            m2 = new_value(o_shift_right, type, p1, m1, 0, 0, v)
            m3 = new_number(unsigned(type), (bits_of(type) - power_for(n2)), v)
            m4 = new_value(o_shift_right, unsigned(type), m2, m3, 0, 0, v)
            m5 = new_value(o_add, type, p1, m4, 0, 0, v)
            m6 = new_number(type, power_for(n2), v)
            w = new_value(o_shift_right, type, m5, m6, 0, 0, v)
            return
          end if
        end if
      end if
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (divides_quickly(n2, type)) then
          p1 = x_of(v)
          if (never_negative(p1, type)) then
            m1 = new_value(o_convert, t_i64, p1, 0, 0, t_i32, v)
            m2 = new_number(t_i64, factor_for(n2), v)
            m3 = new_value(o_multiply, t_i64, m1, m2, 0, 0, v)
            m4 = new_number(t_i64, (power_for(n2) + 31_int64), v)
            m5 = new_value(o_shift_right, t_i64, m3, m4, 0, 0, v)
            w = new_value(o_convert, type, m5, 0, 0, t_i64, v)
            return
          end if
          m1 = new_value(o_convert, t_i64, p1, 0, 0, t_i32, v)
          m2 = new_number(t_i64, factor_for(n2), v)
          m3 = new_value(o_multiply, t_i64, m1, m2, 0, 0, v)
          m4 = new_number(t_i64, (power_for(n2) + 31_int64), v)
          m5 = new_value(o_shift_right, t_i64, m3, m4, 0, 0, v)
          m6 = new_number(t_i64, 63_int64, v)
          m7 = new_value(o_shift_right, t_i64, m1, m6, 0, 0, v)
          m8 = new_value(o_subtract, t_i64, m5, m7, 0, 0, v)
          w = new_value(o_convert, type, m8, 0, 0, t_i64, v)
          return
        end if
      end if
    end if
  end subroutine rules_for_divide

  subroutine rules_for_remainder(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: type, p2, p1, m1, m2
    integer(int64) :: n2
    type = type_of(v)
    if (type_is_whole(type)) then
      if (type_is_signed(type)) then
        p2 = y_of(v)
        if (code_of(p2) == o_constant) then
          n2 = n_of(p2)
          if (n2 == -1_int64) then
            w = new_number(type, 0_int64, v)
            return
          end if
        end if
      end if
      p2 = y_of(v)
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (has_one_bit(n2, type)) then
          p1 = x_of(v)
          if (never_negative(p1, type)) then
            m1 = new_number(type, (n2 - 1_int64), v)
            w = new_value(o_and, type, p1, m1, 0, 0, v)
            return
          end if
        end if
        if (divides_quickly(n2, type)) then
          p1 = x_of(v)
          m1 = new_value(o_divide, type, p1, p2, 0, 0, v)
          m2 = new_value(o_multiply, type, m1, p2, 0, 0, v)
          w = new_value(o_subtract, type, p1, m2, 0, 0, v)
          return
        end if
      end if
    end if
  end subroutine rules_for_remainder

  subroutine rules_for_and(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p2, type, p1, p12, m1, p11
    integer(int64) :: n2, n12
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      if (n2 == 0_int64) then
        type = type_of(v)
        w = new_number(type, 0_int64, v)
        return
      end if
      p1 = x_of(v)
      if (covers(n2, p1)) then
        w = p1
        return
      end if
      if (code_of(p1) == o_and) then
        p12 = y_of(p1)
        if (code_of(p12) == o_constant) then
          type = type_of(v)
          n12 = n_of(p12)
          m1 = new_number(type, iand(n12, n2), v)
          p11 = x_of(p1)
          w = new_value(o_and, type, p11, m1, 0, 0, v)
          return
        end if
      end if
    end if
  end subroutine rules_for_and

  subroutine rules_for_or(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p2, p1
    integer(int64) :: n2
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      if (n2 == 0_int64) then
        p1 = x_of(v)
        w = p1
        return
      end if
    end if
  end subroutine rules_for_or

  subroutine rules_for_xor(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p2, p1, from1, type, p11, p12
    integer(int64) :: n2
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      if (n2 == 0_int64) then
        p1 = x_of(v)
        w = p1
        return
      end if
      if (n2 == 1_int64) then
        p1 = x_of(v)
        if (is_comparison(code_of(p1))) then
          from1 = a_of(p1)
          if (type_is_whole(from1)) then
            type = type_of(v)
            p11 = x_of(p1)
            p12 = y_of(p1)
            w = new_value(opposite(code_of(p1)), type, p11, p12, 0, from1, v)
            return
          end if
        end if
      end if
    end if
  end subroutine rules_for_xor

  subroutine rules_for_shift_left(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p2, p1, type, m1
    integer(int64) :: n2
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      if (n2 == 0_int64) then
        p1 = x_of(v)
        w = p1
        return
      end if
    end if
    type = type_of(v)
    if (type_bytes(type) >= 4) then
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (n2 > 0_int64) then
          if (n2 < 31_int64) then
            m1 = new_number(type, ishft(1_int64, int(n2)), v)
            p1 = x_of(v)
            w = new_value(o_multiply, type, p1, m1, 0, 0, v)
            return
          end if
        end if
      end if
    end if
  end subroutine rules_for_shift_left

  subroutine rules_for_shift_right(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p2, p1
    integer(int64) :: n2
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      if (n2 == 0_int64) then
        p1 = x_of(v)
        w = p1
        return
      end if
    end if
  end subroutine rules_for_shift_right

  subroutine rules_for_compare(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: from, p1, p2, type, p11, p12, from1, m1
    integer(int64) :: n2
    from = a_of(v)
    if (type_is_whole(from)) then
      p1 = x_of(v)
      p2 = y_of(v)
      if (p1 == p2) then
        type = type_of(v)
        w = new_number(type, holds_for_equal(code_of(v)), v)
        return
      end if
    end if
    if (code_of(v) == o_not_equal) then
      if (type_is_whole(from)) then
        p2 = y_of(v)
        if (code_of(p2) == o_constant) then
          n2 = n_of(p2)
          if (n2 == 0_int64) then
            p1 = x_of(v)
            if (is_comparison(code_of(p1))) then
              type = type_of(v)
              p11 = x_of(p1)
              p12 = y_of(p1)
              from1 = a_of(p1)
              w = new_value(code_of(p1), type, p11, p12, 0, from1, v)
              return
            end if
          end if
        end if
      end if
    end if
    if (code_of(v) == o_equal) then
      if (type_is_whole(from)) then
        p2 = y_of(v)
        if (code_of(p2) == o_constant) then
          n2 = n_of(p2)
          if (n2 == 0_int64) then
            p1 = x_of(v)
            if (is_comparison(code_of(p1))) then
              from1 = a_of(p1)
              if (type_is_whole(from1)) then
                type = type_of(v)
                p11 = x_of(p1)
                p12 = y_of(p1)
                w = new_value(opposite(code_of(p1)), type, p11, p12, 0, from1, v)
                return
              end if
            end if
          end if
        end if
      end if
    end if
    if (from == t_i64) then
      p2 = y_of(v)
      if (code_of(p2) == o_constant) then
        n2 = n_of(p2)
        if (is_short(n2)) then
          p1 = x_of(v)
          if (code_of(p1) == o_convert) then
            from1 = a_of(p1)
            if (from1 == t_i32) then
              m1 = new_number(t_i32, n2, v)
              type = type_of(v)
              p11 = x_of(p1)
              w = new_value(code_of(v), type, p11, m1, 0, t_i32, v)
              return
            end if
          end if
        end if
      end if
    end if
    p2 = y_of(v)
    if (code_of(p2) == o_constant) then
      p1 = x_of(v)
      n2 = n_of(p2)
      if (has_result(code_of(v), p1, n2, from)) then
        type = type_of(v)
        w = new_number(type, result_of(code_of(v), p1, n2, from), v)
        return
      end if
    end if
  end subroutine rules_for_compare

  subroutine rules_for_select(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p1, p2, p3, type
    integer(int64) :: n3, n2, n1
    p1 = x_of(v)
    p2 = y_of(v)
    if (p1 == p2) then
      w = p1
      return
    end if
    p3 = z_of(v)
    if (code_of(p3) == o_constant) then
      n3 = n_of(p3)
      if (n3 /= 0_int64) then
        w = p1
        return
      end if
      w = p2
      return
    end if
    if (code_of(p2) == o_constant) then
      n2 = n_of(p2)
      if (n2 == 0_int64) then
        type = type_of(v)
        if (is_truth(p1, type)) then
          if (is_truth(p3, type)) then
            w = new_value(o_and, type, p3, p1, 0, 0, v)
            return
          end if
        end if
      end if
    end if
    if (code_of(p1) == o_constant) then
      n1 = n_of(p1)
      if (n1 == 1_int64) then
        type = type_of(v)
        if (is_truth(p2, type)) then
          if (is_truth(p3, type)) then
            w = new_value(o_or, type, p3, p2, 0, 0, v)
            return
          end if
        end if
      end if
    end if
  end subroutine rules_for_select

  subroutine rules_for_convert(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: from, type, p1, from1, p11, p12, m1, m2
    integer(int64) :: n12
    from = a_of(v)
    type = type_of(v)
    if (same_register(from, type)) then
      p1 = x_of(v)
      w = p1
      return
    end if
    if (type_is_whole(type)) then
      if (type_is_whole(from)) then
        if (type_bytes(from) >= type_bytes(type)) then
          p1 = x_of(v)
          if (code_of(p1) == o_convert) then
            from1 = a_of(p1)
            if (type_is_whole(from1)) then
              p11 = x_of(p1)
              w = new_value(o_convert, type, p11, 0, 0, from1, v)
              return
            end if
          end if
        end if
        if (type_bytes(type) == 8) then
          if (type_bytes(from) < 4) then
            p1 = x_of(v)
            w = new_value(o_convert, type, p1, 0, 0, t_i32, v)
            return
          end if
        end if
      end if
    end if
    if (from == t_i32) then
      if (type_is_long(type)) then
        p1 = x_of(v)
        if (code_of(p1) == o_add) then
          if (type_of(p1) == t_i32) then
            p12 = y_of(p1)
            if (code_of(p12) == o_constant) then
              n12 = n_of(p12)
              if (n12 >= -65536_int64) then
                if (n12 <= 65536_int64) then
                  p11 = x_of(p1)
                  m1 = new_value(o_convert, type, p11, 0, 0, t_i32, v)
                  m2 = new_number(type, n12, v)
                  w = new_value(o_add, type, m1, m2, 0, 0, v)
                  return
                end if
              end if
            end if
          end if
        end if
      end if
    end if
  end subroutine rules_for_convert

  subroutine rules_for_bits(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: p1, type, from1, p11
    integer(int64) :: n1
    p1 = x_of(v)
    if (code_of(p1) == o_constant) then
      type = type_of(v)
      n1 = n_of(p1)
      w = new_number(type, n1, v)
      return
    end if
    if (code_of(p1) == c_bits) then
      from1 = a_of(p1)
      type = type_of(v)
      if (from1 == type) then
        p11 = x_of(p1)
        w = p11
        return
      end if
    end if
  end subroutine rules_for_bits

end module simpler_values
