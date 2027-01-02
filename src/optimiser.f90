! From the operations of a procedure to its machine code, see docs/optimiser.md.
module optimiser
  use buffers, only: buffer, open_buffer, put_text, put_byte_to
  use names, only: name_table, put_name
  use ir, only: code_list, o_call, o_pure
  use values, only: read_procedure, expand_calls, has_late_calls
  use edges, only: tidy_blocks, find_blocks_before, find_dominators, find_loops, split_edges, keep_loops_together
  use copies, only: split_short_copies
  use strides, only: count_in_strides
  use fused, only: fuse_products, join_parts
  use real_bits, only: keep_bits_in_place
  use two_results, only: part_results, repeat_conditions
  use promotion, only: promote_variables
  use simplify, only: simplify_values, has_fewer_edges, remove_unused
  use tail_calls, only: begin_again
  use temporaries, only: place_temporaries
  use memory, only: remove_overwritten
  use branches, only: simplify_branches
  use joins, only: join_ways
  use loops, only: unroll_short_loops, open_single_rounds, open_loops, move_out_of_loops, widen_counters, &
                   move_lanes_out_of_loops
  use places, only: keep_in_loops
  use bundles, only: bundle_operations
  use addresses, only: add_addresses_in_front
  use vectors, only: make_vectors
  use side_by_side, only: join_rounds
  use register_calls, only: call_in_registers, join_functions, take_from_registers, take_arguments
  use values, only: f_itself
  use fixed_conditions, only: split_loops, split_for_strides
  use counters, only: drop_counters, share_counters
  use registers, only: choose_addresses, assign_registers, split_at_loops
  use long_blocks, only: split_in_long_blocks
  use machine_code, only: write_machine_code
  use arm64_code, only: write_arm64_code
  use processor, only: is_arm64
  use arm64_addresses, only: add_distances_in_front, put_constants_in_front
  use a2_lines, only: a2_text, makes_object, labels, foreign_uses
  implicit none
  private
  public :: write_procedure

  type(buffer) :: message

contains

  subroutine write_procedure(list, first, last, table)         ! first: o_procedure, last: o_end_procedure
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last
    type(name_table), intent(in) :: table
    logical :: is_correct, is_changed, is_split, is_joined, has_registers
    integer :: i, save_name
    labels = 0
    foreign_uses = 0
    if (makes_object) call put_text(a2_text, '.procedure ')
    if (.not. makes_object) call put_text(a2_text, ':')
    call put_name(a2_text, table, list%op(first)%a)
    call put_byte_to(a2_text, 10)
    save_name = 0
    has_registers = .false.
    do i = first, last
      if (list%op(i)%code == o_pure .and. list%op(i)%n == f_itself) has_registers = .true.
      if (list%op(i)%code /= o_call) cycle
      if (is_named(table, list%op(i)%a, 'save_place')) save_name = list%op(i)%a
    end do
    call read_procedure(list, first, last, save_name, is_correct)
    if (.not. is_correct) call reject(table, list%op(first)%a)
    call tidy_blocks()
    call find_dominators()
    call make_values_stable(is_changed)
    call begin_again((list%op(first)%a), is_split)
    if (is_split) then
      call tidy_blocks()
      call find_dominators()
      call make_values_stable(is_changed)
    end if
    if (has_late_calls) then
      if (is_changed) call simplify_until_stable()         ! copies of the last round lack the state of their memory
      call join_late_calls()
      call expand_calls(list)
      call tidy_blocks()
      call find_dominators()
      call make_values_stable(is_changed)
    end if
    call split_short_copies(.true., is_split)
    if (is_changed .or. is_split) call simplify_until_stable()         ! is_changed: 12 rounds were not enough
    call improve_loops()
    call join_ways(is_changed)
    if (is_changed) call simplify_values(is_changed)
    call join_functions(is_joined)
    call bundle_operations(is_changed)
    if (is_changed) then
      call remove_unused()
      call open_loops()
      call move_lanes_out_of_loops()
    end if
    call call_in_registers(is_changed)
    if (is_changed .or. is_joined) call simplify_values(is_changed)    ! what uses their results
    call part_results(is_changed)
    if (has_registers) then
      call take_from_registers(is_correct)
      if (.not. is_correct .or. is_arm64) call reject(table, list%op(first)%a)
      call simplify_values(is_changed)
    end if
    call repeat_conditions()
    call keep_bits_in_place()
    call fuse_products()
    call join_parts()
    call choose_addresses()
    if (is_arm64) then
      call open_loops()
      call add_distances_in_front()
      call put_constants_in_front()
    end if
    call remove_unused()
    call take_arguments()
    call split_edges()
    call find_dominators()
    call find_loops()
    call split_at_loops()
    call split_in_long_blocks()
    call assign_registers()
    call keep_loops_together()
    if (is_arm64) call write_arm64_code(table)
    if (.not. is_arm64) call write_machine_code(table)
  end subroutine write_procedure

  subroutine make_values_stable(is_changed)
    logical, intent(out) :: is_changed               ! not yet stable
    integer :: round
    do round = 1, 12
      call split_short_copies(.false., is_changed)
      call simplify_until_stable()
      call promote_variables(is_changed)
      if (is_changed) cycle
      call place_temporaries(is_changed)
      if (is_changed) cycle
      call simplify_branches(is_changed)
      if (is_changed) then
        call tidy_blocks()
        call find_dominators()
        cycle
      end if
      call unroll_short_loops(is_changed)            ! each element of a small array can then become a value
      call tidy_blocks()
      call find_dominators()
      if (.not. is_changed) exit
    end do
  end subroutine make_values_stable

  ! Calls of functions whose operations follow later: a function of the same number once, and in front of the loop if it can
  subroutine join_late_calls()
    logical :: is_changed
    call open_loops()
    call move_out_of_loops(.true.)
    call simplify_values(is_changed)
    call find_dominators()
    call join_ways(is_changed)
    if (is_changed) call simplify_until_stable()
  end subroutine join_late_calls

  subroutine improve_loops()
    logical :: is_changed, has_lanes
    integer :: round
    call remove_overwritten()
    call open_loops()
    do round = 1, 4
      call move_out_of_loops(.true.)                 ! what the conditions need
      if (round == 1) then
        call split_for_strides(is_changed)
        if (is_changed) then
          call tidy_blocks()
          call find_dominators()
          call simplify_until_stable()
          call open_loops()
          call move_out_of_loops(.true.)
        end if
      end if
      call split_loops(round == 1, is_changed)
      if (.not. is_changed) exit
      call tidy_blocks()
      call find_dominators()
      call simplify_until_stable()
      call simplify_branches(is_changed)
      if (is_changed) then
        call tidy_blocks()
        call find_dominators()
        call simplify_until_stable()
      end if
      call open_loops()
    end do
    call keep_in_loops(is_changed)
    if (is_changed) then
      call promote_variables(is_changed)
      call simplify_until_stable()
      call simplify_branches(is_changed)             ! what the loads of these variables have hidden
      if (is_changed) then
        call tidy_blocks()
        call find_dominators()
        call simplify_until_stable()
      end if
      call open_loops()
    end if
    call widen_counters(.true., is_changed)
    if (is_changed) call simplify_values(is_changed)
    call move_out_of_loops(.true.)
    call simplify_values(is_changed)
    call move_out_of_loops(.true.)                   ! what has become simpler
    call add_addresses_in_front()
    call simplify_values(is_changed)                 ! equal sums become one
    call widen_counters(.false., is_changed)
    if (is_changed) call simplify_values(is_changed)
    call remove_unused()                             ! a product that nothing needs has no say in the factor of a counter
    call count_in_strides(.false., is_changed)
    if (is_changed) call simplify_values(is_changed)
    call remove_unused()
    call make_vectors(is_changed)
    has_lanes = is_changed
    if (is_changed) then
      call find_blocks_before()
      call find_dominators()
      call simplify_values(is_changed)
      call open_single_rounds(is_changed)
      if (is_changed) then
        call tidy_blocks()
        call find_dominators()
        call simplify_values(is_changed)
      end if
    end if
    call tidy_blocks()
    call find_dominators()
    call remove_unused()
    call open_loops()
    if (has_lanes) call move_out_of_loops(.false.)   ! what stands around a short inner loop and is the same each time
    do round = 1, 3                                  ! registers, one register, pairs
      call join_rounds(round == 1, is_changed)
      if (.not. is_changed) exit
      call find_blocks_before()
      call find_dominators()
      call simplify_values(is_changed)
      call tidy_blocks()
      call find_dominators()
      call remove_unused()
      call open_loops()
      call move_out_of_loops(.false.)
      call add_addresses_in_front()                  ! the distances of the copies go into their accesses
      call simplify_values(is_changed)
    end do
    call count_in_strides(.true., is_changed)        ! make_vectors knows such products
    if (is_changed) call simplify_values(is_changed)
    call drop_counters(is_changed)
    if (is_changed) call simplify_values(is_changed)
    call share_counters(is_changed)
    if (is_changed) call simplify_values(is_changed)
    call remove_unused()
  end subroutine improve_loops

  function is_named(table, name, text) result(answer)
    type(name_table), intent(in) :: table
    integer, intent(in) :: name
    character(len=*), intent(in) :: text
    logical :: answer
    integer :: i
    answer = .false.
    if (table%first(name + 1) - table%first(name) /= len(text)) return
    do i = 1, len(text)
      if (table%text%c(table%first(name) + i - 1) /= text(i:i)) return
    end do
    answer = .true.
  end function is_named

  subroutine simplify_until_stable()
    logical :: is_changed
    integer :: round
    do round = 1, 4
      call simplify_values(is_changed)
      if (has_fewer_edges) then
        call tidy_blocks()
        call find_dominators()
      end if
      if (.not. is_changed) exit
    end do
    call remove_unused()
  end subroutine simplify_until_stable

  subroutine reject(table, name)
    type(name_table), intent(in) :: table
    integer, intent(in) :: name
    external :: put_error_byte
    integer :: i
    call open_buffer(message, 200)
    call put_text(message, 'operations that do not fit together in procedure ')
    call put_name(message, table, name)
    call put_byte_to(message, 10)
    do i = 1, message%length
      call put_error_byte(ichar(message%c(i)))
    end do
    stop 1
  end subroutine reject

end module optimiser
