! Loops with branches as one block, on trial: both ways are calculated and c_select takes the result of one. vectors.f90 then looks
! whether several rounds fit into one. The loop gets its branches back in any case, because single rounds are faster with them.
module flat_loops
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, t_i32, o_constant, o_and, o_or, o_xor, o_local, o_parameter, o_address, o_load, o_store, &
                o_add, o_subtract, o_multiply, o_shift_left, o_convert, o_divide, o_remainder, o_square_root
  use values, only: code_of, type_of, x_of, y_of, z_of, n_of, index_of, scale_of, a_of, lanes_of, block_of, next_of, first_of, &
                    end_kind, end_value, to_1, to_2, operand, operand_from, make_value, link_last, link_before, unlink, &
                    final_value, is_pure, is_constant, has_list, same_as, c_phi, c_select, e_none, e_jump, e_branch, pass_uses
  use edges, only: sequence, reached_count, loop_head, position, before_first, before_count, before, rename_before
  use operands, only: count_uses
  use processor, only: is_arm64
  use loops, only: can_always_be_loaded
  use value_facts, only: is_truth_within, new_choice, make_choice
  implicit none
  private
  public :: flatten, put_branches_back

  integer, parameter :: most_blocks = 48, most_values = 600, most_choices = 48
  integer :: blocks, block_list(most_blocks)         ! of the loop, the first and the last one always run
  integer :: kind_of(most_blocks), value_of(most_blocks), first_way(most_blocks), second_way(most_blocks)
  integer :: count, value_list(most_values), stood_in(most_values)               ! all values in their order
  integer :: had_x(most_values), had_y(most_values), had_z(most_values), had_code(most_values), had_a(most_values)
  integer :: phis, phi_list(most_choices)
  integer :: choices, choice_list(most_choices)      ! all new values
  integer, allocatable :: uses(:)
  integer :: stores, store_list(most_choices), store_block(most_choices)       ! not in every round

contains

  subroutine flatten(h, fits)
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: i, b, v, last, next
    call find_loop(h, fits)
    if (.not. fits) return
    last = block_list(blocks)
    phis = 0
    choices = 0
    stores = 0
    do i = 2, blocks                                 ! before anything changes
      v = first_of(block_list(i))
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        phis = phis + 1
        if (phis > most_choices) fits = .false.
        if (.not. fits) return
        phi_list(phis) = v
        v = next_of(v)
      end do
    end do
    call share_values()
    do i = 1, phis
      call choose((phi_list(i)), fits)
      if (.not. fits) exit
    end do
    if (fits) call place_stores(fits)
    if (.not. fits) then
      call put_values_back()
      return
    end if
    do i = 2, blocks
      b = block_list(i)
      v = first_of(b)
      do while (v > 0)
        next = next_of(v)
        call unlink(v)
        call link_last(h, v)
        v = next
      end do
    end do
    end_kind(h) = e_branch
    end_value(h) = final_value(value_of(blocks))
    to_1(h) = first_way(blocks)
    to_2(h) = second_way(blocks)
    do i = 2, blocks
      end_kind(block_list(i)) = e_none
      end_value(block_list(i)) = 0
      to_1(block_list(i)) = 0
      to_2(block_list(i)) = 0
    end do
    call rename_before((to_1(h)), last, h)
    call rename_before((to_2(h)), last, h)
    call drop_conditions(h)
  end subroutine flatten

  subroutine drop_conditions(h)                      ! the smaller and the larger one compare themselves
    integer, intent(in) :: h
    integer :: i, v
    call count_uses(uses)
    do i = 1, blocks
      if (kind_of(i) /= e_branch) cycle
      v = final_value(value_of(i))
      if (uses(v) == 0 .and. block_of(v) == h) call unlink(v)
    end do
  end subroutine drop_conditions

  subroutine find_loop(h, fits)                      ! its blocks, if it leaves only at its end and the ways between are harmless
    integer, intent(in) :: h
    logical, intent(out) :: fits
    integer :: i, k, b, v, last
    logical :: is_always_run
    fits = .false.
    blocks = 0
    count = 0
    do i = position(h), reached_count
      b = sequence(i)
      if (loop_head(b) /= h) cycle
      if (blocks == most_blocks) return
      blocks = blocks + 1
      block_list(blocks) = b
      kind_of(blocks) = end_kind(b)
      value_of(blocks) = end_value(b)
      first_way(blocks) = to_1(b)
      second_way(blocks) = to_2(b)
    end do
    if (blocks < 3) return
    last = block_list(blocks)
    if (kind_of(blocks) /= e_branch) return
    if (to_1(last) /= h .and. to_2(last) /= h .or. to_1(last) == to_2(last)) return
    do i = 1, blocks
      b = block_list(i)
      if (i < blocks) then
        if (kind_of(i) /= e_jump .and. kind_of(i) /= e_branch) return
        if (.not. is_later((to_1(b)), i)) return
        if (kind_of(i) == e_branch) then
          if (.not. is_later((to_2(b)), i)) return
        end if
      end if
      if (i > 1) then
        do k = before_first(b), before_first(b) + before_count(b) - 1
          if (loop_head(before(k)) /= h) return
        end do
      end if
      is_always_run = i == 1 .or. i == blocks
      if (.not. is_always_run) is_always_run = all_ways_pass(b, last)
      v = first_of(b)
      do while (v > 0)
        if (count == most_values .or. lanes_of(v) > 0 .or. same_as(v) > 0) return
        count = count + 1
        value_list(count) = v
        stood_in(count) = b
        had_x(count) = x_of(v)
        had_y(count) = y_of(v)
        had_z(count) = z_of(v)
        had_code(count) = code_of(v)
        had_a(count) = a_of(v)
        if (.not. is_always_run) then
          if (.not. is_harmless(v)) return
        end if
        v = next_of(v)
      end do
    end do
    fits = .true.
  end subroutine find_loop

  function is_later(b, i) result(answer)
    integer, intent(in) :: b, i
    logical :: answer
    integer :: k
    answer = .false.
    do k = i + 1, blocks
      if (block_list(k) == b) answer = .true.
    end do
  end function is_later

  ! Can v be calculated in every round? A division or root that the program avoids would set flags of IEEE arithmetic
  function is_harmless(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: code, i, w
    code = code_of(v)
    answer = .true.
    if (code == c_phi .or. code == o_constant .or. code == o_local .or. code == o_parameter .or. code == o_address) return
    if (code == o_store) return
    if (code == o_load) then
      if (can_always_be_loaded(v, (block_list(1)))) return
      do i = 1, count - 1                            ! the first block is there already
        w = value_list(i)
        if (stood_in(i) /= block_list(1)) exit
        if (code_of(w) /= o_load .and. code_of(w) /= o_store) cycle
        if (x_of(w) == x_of(v) .and. index_of(w) == index_of(v) .and. scale_of(w) == scale_of(v) .and. n_of(w) == n_of(v) .and. &
            type_of(w) == type_of(v)) return
      end do
      answer = .false.
      return
    end if
    answer = is_pure(code) .and. code /= o_divide .and. code /= o_remainder .and. code /= o_square_root
  end function is_harmless

  ! The phi v becomes the choice at the branch from which all ways lead to it, with one more choice for each branch between
  subroutine choose(v, fits)
    integer, intent(in) :: v
    logical, intent(inout) :: fits
    integer :: b, d, k, one, other
    b = block_of(v)
    d = block_list(1)                                ! the last block in front of b that every round of the loop reaches b from
    do k = 1, blocks
      if (block_list(k) == b) exit
      if (all_ways_pass((block_list(k)), b)) d = block_list(k)
    end do
    if (end_kind(d) /= e_branch) fits = .false.
    if (.not. fits) return
    call value_behind(d, (to_1(d)), v, one, fits)
    if (fits) call value_behind(d, (to_2(d)), v, other, fits)
    if (.not. fits) return
    call make_choice(v, one, other, final_value(end_value(d)))
    if (code_of(v) == c_select) call join_truths(v)
  end subroutine choose

  subroutine join_truths(v)                          ! a choice of truths as z .and. x or z .or. y, which lanes know
    integer, intent(in) :: v
    integer :: w
    if (.not. is_truth_within((z_of(v)), 2)) return
    if (is_constant(y_of(v)) .and. is_truth_within((x_of(v)), 2)) then
      if (n_of(y_of(v)) /= 0) return
      code_of(v) = o_and
      w = x_of(v)
    else if (is_constant(x_of(v)) .and. is_truth_within((y_of(v)), 2)) then
      if (n_of(x_of(v)) /= 1) return
      code_of(v) = o_or
      w = y_of(v)
    else
      return
    end if
    x_of(v) = z_of(v)
    y_of(v) = w
    z_of(v) = 0
  end subroutine join_truths

  function all_ways_pass(d, b) result(answer)        ! d stands on every way from the first block to b
    integer, intent(in) :: d, b
    logical :: answer
    integer :: i, k
    logical :: is_free(most_blocks)                  ! reached without d
    is_free(1) = block_list(1) /= d
    do i = 2, blocks
      is_free(i) = .false.
      if (block_list(i) == d) cycle
      do k = 1, i - 1
        if (.not. is_free(k)) cycle
        if (first_way(k) == block_list(i)) is_free(i) = .true.
        if (kind_of(k) == e_branch .and. second_way(k) == block_list(i)) is_free(i) = .true.
      end do
    end do
    answer = .true.
    do i = 1, blocks
      if (block_list(i) == b) answer = .not. is_free(i)
    end do
  end function all_ways_pass

  recursive subroutine value_behind(p, s, v, x, fits)          ! what the phi v gets if the way goes from p to s
    integer, intent(in) :: p, s, v
    integer, intent(out) :: x
    logical, intent(inout) :: fits
    integer :: k, one, other
    x = 0
    if (s == block_of(v)) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        if (operand_from(k) == p) x = final_value(operand(k))
      end do
      if (x == 0) fits = .false.
      return
    end if
    if (number_of(s) > number_of((block_of(v)))) fits = .false.          ! this way goes past v
    if (.not. fits) return
    if (end_kind(s) == e_jump) then
      call value_behind(s, (to_1(s)), v, x, fits)
      return
    end if
    call value_behind(s, (to_1(s)), v, one, fits)
    if (fits) call value_behind(s, (to_2(s)), v, other, fits)
    if (.not. fits) return
    x = one
    if (one == other) return
    if (choices == most_choices) fits = .false.
    if (.not. fits) return
    x = new_choice((type_of(v)), one, other, final_value(end_value(s)))
    if (code_of(x) == c_select) call join_truths(x)
    call link_before(x, v)
    choices = choices + 1
    choice_list(choices) = x
  end subroutine value_behind

  ! A store that not every round does. If the round has stored there before, it stores the old value once more. If the other way
  ! has a store to the same place, one of them stores the result of either. The rest get a mask
  subroutine place_stores(fits)
    logical, intent(inout) :: fits
    integer :: i, k, v, w, c, other, p
    do i = 1, count
      v = value_list(i)
      if (code_of(v) /= o_store) cycle
      k = number_of((stood_in(i)))
      if (all_ways_pass((block_list(k)), (block_list(blocks)))) cycle
      if (stores == most_choices) fits = .false.
      if (.not. fits) return
      stores = stores + 1
      store_list(stores) = v
      store_block(stores) = k
    end do
    do i = 1, stores
      v = store_list(i)
      if (block_of(v) == 0) cycle
      k = store_block(i)
      if (k == 0) cycle
      p = only_way_to(k)
      if (p == 0) fits = .false.
      if (.not. fits) return
      w = store_before(v)
      if (w > 0) then
        call condition_of(k, c, fits)
        if (.not. fits) return
        other = y_of(w)
        call add_choice(v, c, (y_of(v)), other, fits)
        cycle
      end if
      w = store_beside(i, p)
      if (w > 0) then                                ! the later one stays
        other = store_list(w)
        if (first_way(p) == block_list(k)) call add_choice(other, (value_of(p)), (y_of(v)), (y_of(other)), fits)
        if (first_way(p) /= block_list(k)) call add_choice(other, (value_of(p)), (y_of(other)), (y_of(v)), fits)
        call unlink(v)
        if (fits) call condition_of(p, c, fits)
        if (.not. fits) return
        z_of(other) = c
        store_block(w) = 0
        cycle
      end if
      do w = 1, i - 1                                ! has moved behind this one
        if (store_block(w) == k .and. block_of(store_list(w)) == 0) fits = .false.
      end do
      call condition_of(k, c, fits)
      if (type_bytes(type_of(v)) < 4 .or. is_arm64) fits = .false.     ! no such masks
      if (.not. fits) return
      z_of(v) = c
    end do
  end subroutine place_stores

  subroutine add_choice(v, c, one, other, fits)      ! what v stores
    integer, intent(in) :: v, c, one, other
    logical, intent(inout) :: fits
    integer :: x
    call add_value(c_select, (type_of(v)), one, other, x, fits)
    if (.not. fits) return
    z_of(x) = final_value(c)
    call link_before(x, v)
    y_of(v) = x
  end subroutine add_choice

  subroutine add_value(code, type, one, other, x, fits)
    integer, intent(in) :: code, type, one, other
    integer, intent(out) :: x
    logical, intent(inout) :: fits
    x = 0
    if (choices == most_choices) fits = .false.
    if (.not. fits) return
    x = make_value(code, type, one, other, 0_int64)
    choices = choices + 1
    choice_list(choices) = x
  end subroutine add_value

  function number_of(b) result(k)
    integer, intent(in) :: b
    integer :: k, i
    k = 0
    do i = 1, blocks
      if (block_list(i) == b) k = i
    end do
  end function number_of

  function only_way_to(k) result(p)                  ! the only block that leads to block k, 0: there are several
    integer, intent(in) :: k
    integer :: p, i, ways
    p = 0
    ways = 0
    do i = 1, k - 1
      if (first_way(i) == block_list(k)) then
        ways = ways + 1
        p = i
      end if
      if (kind_of(i) /= e_branch) cycle
      if (second_way(i) == block_list(k)) then
        ways = ways + 1
        p = i
      end if
    end do
    if (ways /= 1) p = 0
  end function only_way_to

  recursive subroutine condition_of(k, c, fits)      ! of a round that comes through block k. 0: all do
    integer, intent(in) :: k
    integer, intent(out) :: c
    logical, intent(inout) :: fits
    integer :: p, own, one, other, both
    c = 0
    if (all_ways_pass((block_list(k)), (block_list(blocks)))) return
    p = only_way_to(k)
    if (p == 0) fits = .false.
    if (.not. fits) return
    call condition_of(p, c, fits)
    if (.not. fits .or. kind_of(p) == e_jump) return
    own = final_value(value_of(p))
    if (second_way(p) == block_list(k)) then
      call add_value(o_constant, t_i32, 0, 0, one, fits)
      if (fits) call add_value(o_xor, t_i32, own, one, other, fits)
      if (.not. fits) return
      own = other
      n_of(one) = 1
      call link_last((block_list(p)), one)
      call link_last((block_list(p)), own)
    end if
    if (c > 0) then
      call add_value(o_and, t_i32, c, own, both, fits)
      if (.not. fits) return
      call link_last((block_list(p)), both)
      own = both
    end if
    c = own
  end subroutine condition_of

  function store_before(v) result(w)                 ! to the same place in every round, and no other in between
    integer, intent(in) :: v
    integer :: w, i, x
    w = 0
    do i = 1, count
      x = value_list(i)
      if (x == v) return
      if (code_of(x) /= o_store .or. block_of(x) == 0) cycle
      w = 0
      if (are_equal_places(x, v)) w = x
      if (.not. all_ways_pass((stood_in(i)), (block_list(blocks)))) w = 0
    end do
  end function store_before

  ! The store of the other way that belongs to store i: the ways do nothing else and store to the same places in the same order
  function store_beside(i, p) result(w)
    integer, intent(in) :: i, p
    integer :: w, k, j, number, x
    logical :: has_stored
    w = 0
    k = store_block(i)
    if (kind_of(p) == e_jump) return
    j = number_of((first_way(p)))
    if (j == k) j = number_of((second_way(p)))
    if (j < k) return
    if (only_way_to(j) /= p .or. kind_of(k) /= e_jump .or. kind_of(j) /= e_jump .or. first_way(k) /= first_way(j)) return
    has_stored = .false.
    x = first_of(block_list(k))
    do while (x > 0)                                 ! the store moves behind them
      if (x == store_list(i)) has_stored = .true.
      if (has_stored .and. code_of(x) == o_load) return
      x = next_of(x)
    end do
    do number = 1, i - 1
      if (store_block(number) == k .and. block_of(store_list(number)) > 0) return    ! an earlier one stays behind
    end do
    do number = 1, stores
      if (store_block(number) /= j) cycle
      if (are_equal_places((store_list(number)), (store_list(i)))) w = number
      return
    end do
  end function store_beside

  function are_equal_places(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = x_of(a) == x_of(b) .and. index_of(a) == index_of(b) .and. scale_of(a) == scale_of(b) .and. n_of(a) == n_of(b) .and. &
             type_of(a) == type_of(b)
  end function are_equal_places

  ! Both ways often calculate the same address. Then the later value stands for the earlier one
  subroutine share_values()
    integer :: i, k, v, w
    do i = 1, count
      v = value_list(i)
      if (code_of(v) == c_phi .or. has_list(code_of(v))) cycle
      x_of(v) = final_value(x_of(v))
      y_of(v) = final_value(y_of(v))
      z_of(v) = final_value(z_of(v))
      if (stood_in(i) == block_list(1)) cycle
      select case (code_of(v))
      case (o_constant, o_add, o_subtract, o_multiply, o_shift_left, o_convert)
        do k = 1, i - 1
          w = value_list(k)
          if (code_of(w) /= code_of(v) .or. x_of(w) /= x_of(v) .or. y_of(w) /= y_of(v) .or. n_of(w) /= n_of(v)) cycle
          if (type_of(w) /= type_of(v) .or. a_of(w) /= a_of(v) .or. same_as(w) > 0) cycle
          call pass_uses(v, w)
          if (stood_in(i) /= block_list(blocks)) call unlink(v)
          exit
        end do
      end select
    end do
  end subroutine share_values

  subroutine put_values_back()
    integer :: i, v
    do i = 1, choices
      call unlink((choice_list(i)))
    end do
    do i = 1, count
      v = value_list(i)
      code_of(v) = had_code(i)
      a_of(v) = had_a(i)
      if (code_of(v) /= c_phi .or. stood_in(i) /= block_list(1)) then    ! those can have got one more operand
        x_of(v) = had_x(i)
        y_of(v) = had_y(i)
        z_of(v) = had_z(i)
      end if
      same_as(v) = 0
      call unlink(v)
    end do
    do i = 1, count
      call link_last((stood_in(i)), (value_list(i)))
    end do
  end subroutine put_values_back

  subroutine put_branches_back()
    integer :: i, b, h
    h = block_list(1)
    call rename_before((to_1(h)), h, (block_list(blocks)))
    call rename_before((to_2(h)), h, (block_list(blocks)))
    call put_values_back()
    do i = 1, blocks
      b = block_list(i)
      end_kind(b) = kind_of(i)
      end_value(b) = value_of(i)
      to_1(b) = first_way(i)
      to_2(b) = second_way(i)
    end do
  end subroutine put_branches_back

end module flat_loops
