program write_simpler_values
  use written_rules, only: write_rules
  use rules_of_values, only: rules_for_values
  implicit none
  call write_rules(rules_for_values(), 'simpler_values', 'Simpler forms of the operations with values', [character(len=400) :: &
    'ir type_is_real type_is_signed type_bytes t_i32 t_i64 t_u32 t_u64 o_constant o_add o_subtract o_multiply o_divide '// &
    'o_remainder o_and o_or o_xor o_shift_left o_shift_right o_negate o_equal o_not_equal o_less o_less_equal o_greater '// &
    'o_greater_equal o_convert', &
    'values code_of type_of x_of y_of z_of a_of n_of is_constant is_short c_bits c_select', &
    'value_facts new_value new_number moved_place type_is_whole type_is_long same_register is_calm has_one_bit '// &
    'divides_quickly has_inverse covers never_negative has_result result_of is_place is_truth is_comparison opposite holds_for_equal power_for '// &
    'factor_for inverse_of one_of bits_of unsigned'])
end program write_simpler_values
