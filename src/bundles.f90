! Two equal operations of one block become one with two lanes: real and imaginary part, the components of a state, the same
! function of two numbers. A bundle begins where it helps most, at two stores side by side, two calls, two quotients or two roots,
! and takes in the operations that lead there as long as they are equal, too. The block then gets a new order, in which nothing
! stands in front of what it needs.
module bundles
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: t_f64, t_none, o_load, o_store, o_add, o_subtract, o_multiply, o_divide, o_square_root, o_call, o_constant
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, a_of, index_of, block_of, first_of, next_of, lanes_of, &
                    fact_of, end_value, operand, has_list, has_effect, unlink, link_last, resolve, final_value, make_value, &
                    same_as, wide_form, wide_used, grow, m_pure, c_phi, c_wide_call, c_pair, c_lane, c_swap, c_add_subtract
  use edges, only: sequence, reached_count
  use memory, only: open_memory, are_apart
  use processor, only: has_avx2, is_arm64
  implicit none
  private
  public :: bundle_operations

  integer, parameter :: longest = 1000, most_in_memory = 200, deepest = 12, most_trees = 60
  integer, parameter :: b_equal = 1, b_pair = 2, b_swap = 3               ! equal operations, two single values, lanes exchanged

  integer :: bundles_count
  integer, allocatable :: kind(:), low(:), high(:)   ! of each bundle: the values in its lanes
  integer, allocatable :: from_x(:), from_y(:)       ! the bundles with its operands, or 0
  integer, allocatable :: users(:)                   ! bundles that take it in
  integer, allocatable :: made(:)                    ! the value with two lanes

  integer, allocatable :: uses(:)                    ! of each value in the whole procedure
  integer, allocatable :: bundle_of(:)               ! of each value, 0: it stays alone
  integer, allocatable :: place(:)                   ! in the block, 0: elsewhere
  integer, allocatable :: mark(:), state(:)
  integer :: marks

  integer :: members                                 ! operations of the block
  integer, allocatable :: member(:), new_order(:)
  integer :: ordered
  logical :: is_possible
  integer :: accesses                                ! operations with memory, in their order
  integer, allocatable :: access(:)
  !$omp threadprivate(bundles_count, kind, low, high, from_x, from_y, users, made, uses, bundle_of, place, mark, state, marks)
  !$omp threadprivate(members, member, new_order, ordered, is_possible, accesses, access)

contains

  subroutine bundle_operations(is_changed)           ! dominators are known
    logical, intent(out) :: is_changed
    integer :: i, v, k
    is_changed = .false.
    if (.not. (has_avx2 .or. is_arm64)) return
    call grow(uses, values_count + 1)
    call grow(bundle_of, values_count + 1)
    call grow(place, values_count + 1)
    call grow(mark, values_count + 1)
    call grow(state, values_count + 1)
    do i = 1, values_count
      uses(i) = 0
      bundle_of(i) = 0
      place(i) = 0
      mark(i) = 0
      state(i) = 0
    end do
    marks = 0
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        call resolve(v)
        if (has_list(code_of(v))) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            call count_one((operand(k)))
          end do
        else
          call count_one((x_of(v)))
          call count_one((y_of(v)))
        end if
        call count_one((z_of(v)))
        call count_one((index_of(v)))
        v = next_of(v)
      end do
      end_value(sequence(i)) = final_value(end_value(sequence(i)))
      call count_one((end_value(sequence(i))))
    end do
    call open_memory()
    do i = 1, reached_count
      call bundle_block((sequence(i)), is_changed)
    end do
    if (is_changed) wide_used = .true.
  end subroutine bundle_operations

  subroutine count_one(v)
    integer, intent(in) :: v
    if (v > 0) uses(v) = uses(v) + 1
  end subroutine count_one

  subroutine bundle_block(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: i, k, v, w, trees, step, least
    call list_members(b)
    if (members < 2) return
    bundles_count = 0
    trees = 0
    do step = 1, 2                                   ! stores first, then what takes long by itself
      do i = 1, members - 1
        v = member(i)
        if (bundle_of(v) > 0 .or. .not. is_start(v, step)) cycle
        do k = i + 1, members
          w = member(k)
          if (bundle_of(w) > 0) cycle
          if (code_of(w) /= code_of(v)) cycle
          if (step == 1 .and. abs(n_of(w) - n_of(v)) /= 8) cycle
          if (.not. are_equal(v, w)) cycle
          if (trees == most_trees) exit
          trees = trees + 1
          least = 0
          if (code_of(v) == o_divide .or. code_of(v) == o_square_root) least = 1        ! its results wait for each other
          if (n_of(w) < n_of(v)) call try_tree(w, v, least)
          if (n_of(w) >= n_of(v)) call try_tree(v, w, least)
          if (bundle_of(v) > 0) exit
        end do
      end do
    end do
    if (bundles_count > 0) then
      call find_order()
      call write_block(b)
      is_changed = .true.
    end if
    do i = 1, members
      place(member(i)) = 0
      bundle_of(member(i)) = 0
    end do
  end subroutine bundle_block

  subroutine list_members(b)                         ! members = 0: the block is not suitable
    integer, intent(in) :: b
    integer :: v
    logical :: has_start
    members = 0
    accesses = 0
    has_start = .false.
    v = first_of(b)
    do while (v > 0)
      if (code_of(v) /= c_phi) then
        members = members + 1
        call grow(member, members)
        member(members) = v
        has_start = has_start .or. is_start(v, 1) .or. is_start(v, 2)
        if (touches_memory(v)) then
          accesses = accesses + 1
          call grow(access, accesses)
          access(accesses) = v
        end if
        if (lanes_of(v) > 0) accesses = most_in_memory + 1               ! part of a loop with vectors
      end if
      if (members > longest .or. accesses > most_in_memory) exit
      v = next_of(v)
    end do
    if (v > 0 .or. .not. has_start) then
      members = 0
      return
    end if
    do v = 1, members
      place(member(v)) = v
    end do
  end subroutine list_members

  function is_start(v, step) result(answer)
    integer, intent(in) :: v, step
    logical :: answer
    integer :: code
    code = code_of(v)
    answer = .false.
    if (type_of(v) /= t_f64) return
    if (step == 1) answer = code == o_store
    if (step == 2) answer = code == o_divide .or. code == o_square_root .or. is_function(v)
  end function is_start

  function is_function(v) result(answer)             ! with a form for several lanes
    integer, intent(in) :: v
    logical :: answer
    integer :: k
    answer = .false.
    if (code_of(v) /= o_call) return
    if (n_of(v) /= m_pure .or. y_of(v) > 2 .or. type_of(v) /= t_f64) return
    do k = x_of(v), x_of(v) + y_of(v) - 1
      if (type_of(operand(k)) /= t_f64) return
    end do
    answer = wide_form((a_of(v)), lanes_of_call()) > 0
  end function is_function

  function lanes_of_call() result(count)             ! of the smallest register for which C has such functions
    integer :: count
    count = 4
    if (is_arm64) count = 2
  end function lanes_of_call

  function touches_memory(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = code_of(v) == o_load .or. has_effect(code_of(v))
    if (code_of(v) == o_call) answer = n_of(v) /= m_pure
  end function touches_memory

  ! ------ Which operations are equal

  function are_equal(v, w) result(answer)            ! one instruction can do both
    integer, intent(in) :: v, w
    logical :: answer
    integer :: code
    answer = .false.
    if (v == w .or. v == 0 .or. w == 0) return
    if (place(v) == 0 .or. place(w) == 0 .or. bundle_of(v) > 0 .or. bundle_of(w) > 0) return
    code = code_of(v)
    if (type_of(v) /= t_f64 .or. type_of(w) /= t_f64) return
    if (code == o_subtract .and. code_of(w) == o_add) then
      answer = .true.
    else if (code /= code_of(w)) then
      return
    else if (code == o_load .or. code == o_store) then
      answer = x_of(v) == x_of(w) .and. abs(n_of(v) - n_of(w)) == 8 .and. index_of(v) + index_of(w) + z_of(v) + z_of(w) == 0
    else if (code == o_call) then
      if (a_of(v) == a_of(w)) answer = is_function(v) .and. is_function(w)
    else
      answer = code == o_add .or. code == o_subtract .or. code == o_multiply .or. code == o_divide .or. code == o_square_root
    end if
    if (.not. answer) return
    answer = .not. depends_on(v, w) .and. .not. depends_on(w, v)
  end function are_equal

  function depends_on(v, w) result(answer)           ! v needs the result of w
    integer, intent(in) :: v, w
    logical :: answer
    answer = .false.
    if (place(v) < place(w)) return
    marks = marks + 1
    answer = finds(v, w)
  end function depends_on

  recursive function finds(v, w) result(answer)
    integer, intent(in) :: v, w
    logical :: answer
    integer :: k
    answer = .false.
    if (v == 0) return
    answer = v == w
    if (answer) return
    if (place(v) <= place(w) .or. mark(v) == marks) return
    mark(v) = marks
    if (has_list(code_of(v))) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        answer = finds((operand(k)), w)
        if (answer) return
      end do
    else
      answer = finds((x_of(v)), w)
      if (answer) return
      answer = finds((y_of(v)), w)
      if (answer) return
    end if
    answer = finds((z_of(v)), w)
    if (answer) return
    answer = finds((index_of(v)), w)
  end function finds

  ! ------ Trees of bundles

  subroutine try_tree(v, w, least)                   ! least: the gain has to be larger
    integer, intent(in) :: v, w, least
    integer :: before, k
    before = bundles_count
    k = bundle(v, w, 0)
    is_possible = gain_of(before + 1) > least
    if (is_possible) call find_order()
    if (is_possible) return
    do k = before + 1, bundles_count
      if (from_x(k) > 0) users(from_x(k)) = users(from_x(k)) - 1
      if (from_y(k) > 0) users(from_y(k)) = users(from_y(k)) - 1
      if (kind(k) /= b_equal) cycle
      bundle_of(low(k)) = 0
      bundle_of(high(k)) = 0
    end do
    bundles_count = before
  end subroutine try_tree

  function new_bundle(what, v, w) result(k)
    integer, intent(in) :: what, v, w
    integer :: k
    bundles_count = bundles_count + 1
    k = bundles_count
    call grow(kind, k)
    call grow(low, k)
    call grow(high, k)
    call grow(from_x, k)
    call grow(from_y, k)
    call grow(users, k)
    call grow(made, k)
    kind(k) = what
    low(k) = v
    high(k) = w
    from_x(k) = 0
    from_y(k) = 0
    users(k) = 0
    made(k) = 0
  end function new_bundle

  recursive function bundle(v, w, depth) result(k)   ! with v in the low lane
    integer, intent(in) :: v, w, depth
    integer :: k, x, y, other_x, other_y, part
    k = bundle_of(v)
    if (k > 0) then
      if (low(k) == v .and. high(k) == w) return
      if (low(k) == w .and. high(k) == v) then
        part = k
        k = new_bundle(b_swap, v, w)
        from_x(k) = part
        users(part) = users(part) + 1
        return
      end if
    end if
    if (depth > deepest .or. .not. are_equal(v, w)) then
      k = new_bundle(b_pair, v, w)
      return
    end if
    if (code_of(v) == o_load .and. n_of(v) > n_of(w)) then
      part = new_bundle(b_equal, w, v)
      bundle_of(v) = part
      bundle_of(w) = part
      users(part) = 1
      k = new_bundle(b_swap, v, w)
      from_x(k) = part
      return
    end if
    k = new_bundle(b_equal, v, w)
    bundle_of(v) = k
    bundle_of(w) = k
    if (code_of(v) == o_load) return
    call find_operands(v, x, y)
    call find_operands(w, other_x, other_y)
    if (code_of(w) == o_add .or. code_of(w) == o_multiply) then
      if (likeness(x, other_y, 2) + likeness(y, other_x, 2) > likeness(x, other_x, 2) + likeness(y, other_y, 2)) then
        part = other_x
        other_x = other_y
        other_y = part
      end if
    end if
    if (x > 0) then
      part = bundle(x, other_x, depth + 1)
      from_x(k) = part
      users(part) = users(part) + 1
    end if
    if (y > 0) then
      part = bundle(y, other_y, depth + 1)
      from_y(k) = part
      users(part) = users(part) + 1
    end if
  end function bundle

  subroutine find_operands(v, x, y)                  ! those that go into lanes
    integer, intent(in) :: v
    integer, intent(out) :: x, y
    x = x_of(v)
    y = y_of(v)
    if (code_of(v) == o_store) then
      x = 0
    else if (code_of(v) == o_call) then              ! the last operand is the first argument
      x = operand(x_of(v) + y_of(v) - 1)
      y = 0
      if (y_of(v) == 2) y = operand(x_of(v))
    end if
  end subroutine find_operands

  recursive function likeness(v, w, depth) result(n) ! how much the two have in common
    integer, intent(in) :: v, w, depth
    integer :: n, straight, crossed
    n = 0
    if (v == 0 .or. w == 0) return
    if (v == w) n = 3
    if (n > 0 .or. .not. are_equal(v, w)) return
    n = 1
    if (code_of(v) == o_load) n = 4
    if (depth == 0 .or. code_of(v) == o_load .or. code_of(v) == o_call) return
    straight = likeness((x_of(v)), (x_of(w)), depth - 1) + likeness((y_of(v)), (y_of(w)), depth - 1)
    crossed = 0
    if (code_of(w) == o_add .or. code_of(w) == o_multiply) &
      crossed = likeness((x_of(v)), (y_of(w)), depth - 1) + likeness((y_of(v)), (x_of(w)), depth - 1)
    n = n + max(straight, crossed)
  end function likeness

  function gain_of(first) result(gain)               ! about in cycles, of the bundles from the first one on
    integer, intent(in) :: first
    integer :: gain, k, code
    gain = 0
    do k = first, bundles_count
      if (kind(k) /= b_equal) then
        if (.not. are_constants((low(k)), (high(k)))) gain = gain - 1
        cycle
      end if
      code = code_of(low(k))
      gain = gain + 1
      if (code == o_divide) gain = gain + 1
      if (code == o_square_root) gain = gain + 2
      if (code == o_call) gain = gain + 20
      if (code == o_store) cycle
      if (uses(high(k)) > users(k)) gain = gain - 1  ! also needed alone. The low lane is there without an instruction
    end do
  end function gain_of

  function are_constants(v, w) result(answer)        ! one load gives both
    integer, intent(in) :: v, w
    logical :: answer
    answer = code_of(v) == o_constant .and. code_of(w) == o_constant
  end function are_constants

  ! ------ A new order

  subroutine find_order()                            ! is_possible: there is one
    integer :: i
    is_possible = .true.
    ordered = 0
    call grow(new_order, members + 1)
    do i = 1, members
      state(member(i)) = 0
    end do
    do i = 1, members
      call place_value((member(i)))
      if (.not. is_possible) return
    end do
  end subroutine find_order

  recursive subroutine place_value(v)                ! behind all that it needs, a bundle behind what one of its two needs
    integer, intent(in) :: v
    integer :: k, w
    if (v == 0) return
    if (place(v) == 0) return
    k = bundle_of(v)
    w = v
    if (k > 0) w = low(k)
    if (state(w) == 2) return
    if (state(w) == 1) is_possible = .false.         ! it needs itself
    if (.not. is_possible) return
    state(w) = 1
    call place_needs(w)
    if (k > 0) call place_needs((high(k)))
    if (.not. is_possible) return
    state(w) = 2
    ordered = ordered + 1
    new_order(ordered) = w
  end subroutine place_value

  recursive subroutine place_needs(v)
    integer, intent(in) :: v
    integer :: k, w
    if (has_list(code_of(v))) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        call place_value((operand(k)))
      end do
    else
      call place_value((x_of(v)))
      call place_value((y_of(v)))
    end if
    call place_value((z_of(v)))
    call place_value((index_of(v)))
    if (.not. touches_memory(v)) return
    do k = 1, accesses
      w = access(k)
      if (w == v .or. .not. is_possible) return
      if (code_of(v) == o_load .and. code_of(w) == o_load) cycle
      if (bundle_of(v) > 0 .and. bundle_of(v) == bundle_of(w)) cycle      ! two stores side by side
      if (code_of(w) == o_store .and. (code_of(v) == o_load .or. code_of(v) == o_store)) then
        if (are_apart(w, v, 0)) cycle
      else if (code_of(v) == o_store .and. code_of(w) == o_load) then
        if (are_apart(v, w, 0)) cycle
      end if
      call place_value(w)
    end do
  end subroutine place_needs

  ! ------ The block as it will be

  subroutine write_block(b)
    integer, intent(in) :: b
    integer :: i, v, w, k
    do i = 1, members
      call unlink((member(i)))
    end do
    do i = 1, ordered
      v = new_order(i)
      k = bundle_of(v)
      if (k == 0) then
        call resolve(v)
        call link_last(b, v)
        cycle
      end if
      w = value_of(b, k)
      if (code_of(v) == o_store) cycle
      if (uses(low(k)) > users(k)) call take_lane(b, w, 0, (low(k)))
      if (uses(high(k)) > users(k)) call take_lane(b, w, 1, (high(k)))
    end do
  end subroutine write_block

  subroutine take_lane(b, w, lane, v)
    integer, intent(in) :: b, w, lane, v
    integer :: s
    s = make_value(c_lane, t_f64, w, 0, int(lane, int64))
    call link_last(b, s)
    same_as(v) = s
  end subroutine take_lane

  recursive function value_of(b, k) result(w)
    integer, intent(in) :: b, k
    integer :: w, v, x, y, code
    w = made(k)
    if (w > 0) return
    v = low(k)
    x = 0
    y = 0
    if (kind(k) == b_pair) then
      w = make_value(c_pair, t_f64, final_value(v), final_value(high(k)), 0_int64)
    else
      if (from_x(k) > 0) x = value_of(b, (from_x(k)))
      if (from_y(k) > 0) y = value_of(b, (from_y(k)))
      code = code_of(v)
      if (kind(k) == b_swap) then
        w = make_value(c_swap, t_f64, x, 0, 0_int64)
      else if (code == o_load .or. code == o_store) then
        w = make_value(code, t_f64, final_value(x_of(v)), y, n_of(v))
        if (fact_of(v) == fact_of(high(k))) fact_of(w) = fact_of(v)
      else if (code == o_call) then
        w = make_value(c_wide_call, t_f64, x, y, 0_int64)
        a_of(w) = wide_form((a_of(v)), lanes_of_call())
      else
        if (code_of(high(k)) /= code) code = c_add_subtract
        w = make_value(code, t_f64, x, y, 0_int64)
      end if
    end if
    lanes_of(w) = 2
    call link_last(b, w)
    made(k) = w
  end function value_of

end module bundles
