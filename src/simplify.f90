! Simpler values: numbers calculated here, constants of a chain together at its end, equal values only once, unused ones gone.
module simplify
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, o_call, o_constant, o_address, o_procedure_address, o_local, o_parameter, o_load, &
                o_store, o_add, o_xor, o_equal, o_not_equal
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, a_of, block_of, next_of, before_of, operand, &
                    operand_from, is_reached, first_of, end_kind, end_value, to_1, to_2, final_value, link_first, order, unlink, &
                    grow, has_effect, is_pure, is_commutative, is_constant, is_short, resolve, only_variable_at, lanes_of, &
                    m_pure, c_phi, c_rare, e_jump, e_branch, is_distant, replace, has_replaced
  use operands, only: list_operands, listed, listed_count, resolve_all
  use value_facts, only: new_number, moved_place, canonical, is_calm, is_comparison, mirrored
  use simpler_values, only: find_simpler
  use constant_results, only: find_constant_result
  use edges, only: sequence, walk, reached_count, dominates, is_open, is_entered
  use fixed_data, only: find_fixed_number
  use memory, only: open_memory, start_state, note_effect, leave_state, state, state_before, made_by, passes, has_stopped
  implicit none
  private
  public :: simplify_values, remove_unused, state_of

  integer, allocatable :: bucket(:), bucket_next(:)
  integer :: buckets
  integer, allocatable :: waiting(:), is_used(:)     ! 1: used
  logical, public :: has_fewer_edges                 ! the last round has taken a branch away, so the blocks have to be tidied

  integer, allocatable :: state_of(:)                ! of the memory that a load finds, as early as possible

contains

  ! Each value comes behind its operands, so one round is enough, unless a loop brings something back to its beginning
  subroutine simplify_values(needs_round)
    logical, intent(out) :: needs_round
    integer :: i, b, v, next, place
    logical :: has_closed
    needs_round = .false.
    has_closed = .false.
    has_fewer_edges = .false.
    call open_buckets()
    call open_memory()
    do i = 1, reached_count
      b = walk(i)
      v = first_of(b)
      if (.not. is_entered(b)) then
        has_closed = .true.
        do while (v > 0)
          call resolve(v)
          v = next_of(v)
        end do
        cycle
      end if
      call start_state(b)
      do while (v > 0)
        next = next_of(v)
        place = x_of(v)
        call resolve(v)
        call treat(v)
        if (place /= x_of(v) .and. has_effect(code_of(v))) then
          if (has_stopped(v)) needs_round = .true.
        end if
        call note_effect(v)
        v = next
      end do
      call leave_state(b)
      call simplify_end(b)
    end do
    do i = 1, reached_count                          ! phis have operands from blocks further down
      if (.not. is_reached(walk(i))) cycle
      v = first_of(walk(i))
      do while (v > 0)
        if (code_of(v) /= c_phi) exit
        call resolve(v)
        if (single_operand(v) > 0) needs_round = .true.
        v = next_of(v)
      end do
    end do
    if (.not. has_closed) has_replaced = .false.
  end subroutine simplify_values

  subroutine open_buckets()
    integer :: i
    buckets = 256
    do while (buckets < values_count)
      buckets = 2*buckets
    end do
    call grow(bucket, buckets)
    do i = 1, buckets
      bucket(i) = 0
    end do
    call grow(bucket_next, values_count + 1)
  end subroutine open_buckets

  recursive subroutine treat(v)                      ! v stands in its block and has final operands
    integer, intent(in) :: v
    integer :: w, last
    if (lanes_of(v) > 0) return
    last = before_of(v)
    if (code_of(v) == c_phi) then
      call treat_phi(v)
    else if (code_of(v) == o_load .or. code_of(v) == o_store) then
      call treat_access(v)
      if (code_of(v) == o_store) return
      w = simpler_load(v)
      if (w == v) call treat_load(v)
      if (w /= v) call replace_by_new(v, w, last)
    else if (code_of(v) == o_call .and. n_of(v) == m_pure) then
      call find_equal(v, w)
      call replace(v, w)
    else if (is_pure(code_of(v))) then
      w = v
      if (code_of(v) == o_constant) then
        if (.not. type_is_real(type_of(v))) n_of(v) = canonical((type_of(v)), (n_of(v)))
      else if (code_of(v) == c_rare) then
        call simplify_rare(v, w)
      else
        call put_constant_second(v)
        call calculate_constant(v, w)
        if (w == v) call find_simpler(v, w)
      end if
      if (w == v) then
        call find_equal(v, w)
        call replace(v, w)
      else
        call replace_by_new(v, w, last)
      end if
    end if
  end subroutine treat

  ! w is a new value or another one. Further new ones can stand in front of v, behind the last one that was there
  recursive subroutine replace_by_new(v, w, last)
    integer, intent(in) :: v, w, last
    integer :: u, next
    u = first_of(block_of(v))
    if (last > 0) u = next_of(last)
    do while (u /= v)
      next = next_of(u)
      call resolve(u)
      call treat(u)
      u = next
    end do
    call replace(v, final_value(w))
  end subroutine replace_by_new

  subroutine put_constant_second(v)                  ! so that equal operations look the same, and rules find it there
    integer, intent(in) :: v
    integer :: k, code
    code = code_of(v)
    if (.not. is_constant(x_of(v)) .or. is_constant(y_of(v)) .or. y_of(v) == 0) return
    if (.not. is_commutative(code) .and. .not. is_comparison(code)) return
    if (is_comparison(code)) then
      if (type_is_real(a_of(v))) return
      code_of(v) = mirrored(code)
    end if
    k = x_of(v)
    x_of(v) = y_of(v)
    y_of(v) = k
  end subroutine put_constant_second

  subroutine calculate_constant(v, w)
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer(int64) :: n
    logical :: is_known
    call find_constant_result(v, n, is_known)
    if (is_known) w = new_number((type_of(v)), n, v)
  end subroutine calculate_constant

  subroutine find_equal(v, w)                        ! w = v: there is none, and later ones find v
    integer, intent(in) :: v
    integer, intent(out) :: w
    integer :: place, k, last
    logical :: is_near, is_free
    place = code_of(v) + 64*type_of(v)               ! below 2**24 after each step, so that nothing overflows
    if (code_of(v) == o_call) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        place = iand(31*place + mark_of(operand(k)), 16777215)
      end do
    else
      place = iand(31*place + mark_of(x_of(v)), 16777215)
      place = iand(31*place + mark_of(y_of(v)), 16777215)
    end if
    place = iand(31*place + iand(a_of(v), 1048575), 16777215)
    place = iand(31*place + mixed_bits(n_of(v)), 16777215)
    is_near = stays_near(v)
    if (is_near) place = iand(31*place + block_of(v), 16777215)
    if (code_of(v) == o_load) place = iand(31*place + state_of(v), 16777215)
    place = 1 + iand(place, buckets - 1)
    is_free = code_of(v) == o_local .or. code_of(v) == o_parameter .or. (code_of(v) == o_constant .and. .not. is_near)
    last = 0
    w = bucket(place)
    do while (w > 0)
      if (is_out_of_reach(w, v)) then       ! also for all values to come
        if (last == 0) bucket(place) = bucket_next(w)
        if (last > 0) bucket_next(last) = bucket_next(w)
      else if ((block_of(w) == block_of(v) .or. .not. is_near) .and. is_equal(v, w)) then
        if (is_distant(v) == 1) is_distant(w) = 1
        return
      else
        last = w
      end if
      w = bucket_next(w)
    end do
    call grow(bucket_next, v)
    bucket_next(v) = bucket(place)
    bucket(place) = v
    w = v
    if (.not. is_free .or. block_of(v) == order(1)) return
    call unlink(v)                                   ! it takes no register, so it can stand in front of everything
    call link_first(order(1), v)
  end subroutine find_equal

  function stays_near(v) result(answer)              ! a register for the way through the procedure costs more than a new value
    integer, intent(in) :: v
    logical :: answer
    answer = code_of(v) == o_address .or. code_of(v) == o_procedure_address
    if (code_of(v) == o_constant .and. .not. type_is_real(type_of(v))) answer = .not. is_short(n_of(v))
  end function stays_near

  function mixed_bits(n) result(bits)                ! below 2**20. A real number can have all but the highest ones 0
    integer(int64), intent(in) :: n
    integer :: bits
    bits = int(iand(ieor(ieor(n, ishft(n, -20)), ishft(n, -40)), 1048575_int64))
  end function mixed_bits

  ! Each block has such a value for itself. What uses them is equal all the same
  function is_same(x, y) result(answer)
    integer, intent(in) :: x, y
    logical :: answer
    answer = x == y
    if (answer .or. x == 0 .or. y == 0) return
    if (code_of(x) /= code_of(y) .or. .not. stays_near(x)) return
    answer = type_of(x) == type_of(y) .and. a_of(x) == a_of(y) .and. n_of(x) == n_of(y)
  end function is_same

  function mark_of(x) result(mark)                   ! the same number for two operands that are the same
    integer, intent(in) :: x
    integer :: mark
    mark = x
    if (x == 0) return
    if (stays_near(x)) mark = mixed_bits(n_of(x) + a_of(x))
  end function mark_of

  function is_out_of_reach(w, v) result(answer)       ! the walk has left the blocks that the one of w dominates
    integer, intent(in) :: w, v
    logical :: answer
    answer = .false.
    if (block_of(w) == block_of(v)) return
    answer = block_of(w) == 0
    if (.not. answer) answer = .not. dominates(block_of(w), block_of(v))
  end function is_out_of_reach

  function is_equal(v, w) result(answer)
    integer, intent(in) :: v, w
    logical :: answer
    integer :: k
    answer = code_of(v) == code_of(w) .and. type_of(v) == type_of(w) .and. a_of(v) == a_of(w) .and. n_of(v) == n_of(w) .and. &
             z_of(v) == z_of(w)
    if (.not. answer) return
    if (code_of(v) == o_call) then
      answer = y_of(v) == y_of(w)
      if (.not. answer) return
      do k = 0, y_of(v) - 1
        if (.not. is_same((operand(x_of(v) + k)), (operand(x_of(w) + k)))) answer = .false.
      end do
      return
    end if
    answer = is_same((x_of(v)), (x_of(w))) .and. is_same((y_of(v)), (y_of(w)))
    if (.not. answer .or. code_of(v) /= o_load) return
    answer = state_of(v) == state_of(w)
  end function is_equal

  subroutine treat_phi(v)
    integer, intent(in) :: v
    integer :: w
    w = single_operand(v)
    if (w > 0) call replace(v, w)
  end subroutine treat_phi

  function single_operand(v) result(w)               ! that the phi v has on all ways, 0: there is none
    integer, intent(in) :: v
    integer :: k, w, x
    w = 0
    do k = x_of(v), x_of(v) + y_of(v) - 1
      x = operand(k)
      if (x == v .or. x == w) cycle
      if (.not. is_open((operand_from(k)), (block_of(v)))) cycle
      if (w > 0) then
        if (.not. (is_constant(x) .and. is_constant(w))) exit
        if (n_of(x) /= n_of(w) .or. type_of(x) /= type_of(w)) exit
        cycle
      end if
      w = x
    end do
    if (k < x_of(v) + y_of(v)) w = 0
    if (w == 0) return
    if (is_constant(w)) then                         ! it can stand in a block that does not lead here
      if (block_of(w) > 0) then
        if (.not. dominates(block_of(w), block_of(v))) w = 0
      end if
    end if
  end function single_operand

  recursive subroutine treat_access(v)                         ! numbers of the address go into the instruction
    integer, intent(in) :: v
    integer :: x, k, w
    x = x_of(v)
    do while (code_of(x) == o_add)
      if (.not. is_constant(y_of(x))) return
      if (.not. is_calm(n_of(y_of(x)))) return
      if (abs(n_of(y_of(x)) + n_of(v)) > 1073741824_int64) return
      n_of(v) = n_of(v) + n_of(y_of(x))
      x = x_of(x)
      x_of(v) = x
    end do
    ! An inner procedure read in the place of its call has addresses in the memory of its host without their variable. Only here all
    ! distances are in the address. Before, it can lead into another variable
    if (code_of(x) /= o_local .or. a_of(x) > 0) return
    k = only_variable_at(n_of(x) + n_of(v))
    if (k == 0) return
    w = moved_place(x, (n_of(v)), v)
    a_of(w) = k
    call treat(w)
    x_of(v) = final_value(w)
    n_of(v) = 0
  end subroutine treat_access

  recursive subroutine treat_load(v)                 ! a value that a store wrote or another load found is known
    integer, intent(in) :: v
    integer :: s, c, step, w
    s = state
    do step = 1, 40
      c = made_by(s)
      if (c > 0) then
        if (code_of(c) == o_store .and. lanes_of(c) == 0) then
          if (x_of(c) == x_of(v) .and. n_of(c) == n_of(v) .and. is_same_kind(type_of(c), type_of(v))) then
            w = y_of(c)
            call replace(v, w)
            return
          end if
        end if
      end if
      if (.not. passes(s, v)) exit
      s = state_before(s)
    end do
    call grow(state_of, values_count + 1)
    state_of(v) = s
    call find_equal(v, w)
    call replace(v, w)
  end subroutine treat_load

  function is_same_kind(a, b) result(answer)         ! types whose numbers stand in a register as they stand in memory
    integer, intent(in) :: a, b
    logical :: answer
    answer = type_bytes(a) == type_bytes(b) .and. type_bytes(a) >= 4 .and. (type_is_real(a) .eqv. type_is_real(b))
  end function is_same_kind

  subroutine simplify_rare(v, w)                     ! the condition as a comparison, n tells its meaning
    integer, intent(in) :: v
    integer, intent(inout) :: w
    integer :: z
    logical :: is_turned
    z = z_of(v)
    if (is_constant(z)) then
      if (n_of(z) == 0 .and. n_of(v) == 0) w = x_of(v)
      if (n_of(z) /= 0 .and. n_of(v) == 1) w = x_of(v)
      return
    end if
    if (.not. is_constant(y_of(z))) return
    is_turned = code_of(z) == o_xor .and. n_of(y_of(z)) == 1
    if (is_turned) is_turned = is_comparison(code_of(x_of(z)))
    if (code_of(z) == o_equal .and. .not. type_is_real(a_of(z))) is_turned = n_of(y_of(z)) == 0
    if (.not. is_turned) return
    z_of(v) = x_of(z)
    n_of(v) = 1 - n_of(v)
  end subroutine simplify_rare

  function simpler_load(v) result(w)                 ! from a table that no program changes
    integer, intent(in) :: v
    integer :: w, x
    integer(int64) :: n
    logical :: is_known
    w = v
    x = x_of(v)
    if (code_of(x) /= o_address .or. lanes_of(v) > 0) return
    call find_fixed_number((a_of(x)), n_of(x) + n_of(v), (type_of(v)), n, is_known)
    if (is_known) w = new_number((type_of(v)), n, v)
  end function simpler_load

  subroutine simplify_end(b)
    integer, intent(in) :: b
    integer :: v, k
    end_value(b) = final_value(end_value(b))
    if (end_kind(b) /= e_branch) return
    v = end_value(b)
    do while (code_of(v) == o_equal .or. code_of(v) == o_not_equal .or. code_of(v) == o_xor)
      if (code_of(v) == o_xor) then                  ! the opposite of a condition, or a comparison of it with 0
        if (.not. is_opposite(v)) exit
      else
        if (.not. is_constant(y_of(v)) .or. type_is_real(a_of(v))) exit
        if (n_of(y_of(v)) /= 0 .or. type_bytes(a_of(v)) /= 4) exit
      end if
      if (code_of(v) /= o_not_equal) then
        k = to_1(b)
        to_1(b) = to_2(b)
        to_2(b) = k
      end if
      v = x_of(v)
      end_value(b) = v
    end do
    if (.not. is_constant(v)) return
    if (n_of(v) == 0) to_1(b) = to_2(b)
    end_kind(b) = e_jump
    end_value(b) = 0
    has_fewer_edges = .true.
  end subroutine simplify_end

  function is_opposite(v) result(answer)             ! v = x ^ 1 of a comparison x
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (.not. is_constant(y_of(v)) .or. lanes_of(v) > 0) return
    if (n_of(y_of(v)) == 1) answer = is_comparison(code_of(x_of(v)))
  end function is_opposite

  ! ------ Unused values

  subroutine remove_unused()
    integer :: i, b, v, next, count, k
    call grow(waiting, values_count + 1)
    call grow(is_used, values_count + 1)
    do i = 1, values_count
      is_used(i) = 0
    end do
    count = 0
    call resolve_all()
    do i = 1, reached_count
      b = sequence(i)
      v = first_of(b)
      do while (v > 0)
        if (has_effect(code_of(v))) then
          is_used(v) = 1
          count = count + 1
          waiting(count) = v
        end if
        v = next_of(v)
      end do
      call note(end_value(b), count)
    end do
    do while (count > 0)
      v = waiting(count)
      count = count - 1
      call list_operands(v)
      do k = 1, listed_count
        call note((listed(k)), count)
      end do
    end do
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (is_used(v) == 0) call unlink(v)
        v = next
      end do
    end do
  end subroutine remove_unused

  subroutine note(v, count)
    integer, intent(in) :: v
    integer, intent(inout) :: count
    if (v == 0) return
    if (is_used(v) == 1) return
    is_used(v) = 1
    count = count + 1
    waiting(count) = v
  end subroutine note

end module simplify
