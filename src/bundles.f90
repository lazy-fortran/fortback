! Two equal operations of one block become one with two lanes: real and imaginary part, the components of a state, the same
! function of two numbers. A bundle begins where it helps most, at two stores side by side, two calls, two quotients or two roots,
! and takes in the operations that lead there as long as they are equal, too. The block then gets a new order, in which nothing
! stands in front of what it needs.
!
! With AVX2 the same happens once more to the values with two lanes, which gives four. width is the number of lanes that each of
! the two has. Behind the last value with four lanes, and in front of calls, c_quiet empties the upper halves of the registers.
module bundles
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: o_smaller, o_larger, &
                t_f64, t_i32, o_call_address, o_copy_memory, o_clear_memory, o_load, o_store, o_add, o_subtract, o_multiply, &
                o_divide, o_square_root, o_negate, o_xor, o_call, o_constant, type_is_real
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, a_of, index_of, block_of, first_of, next_of, &
                    lanes_of, fact_of, operand, has_effect, unlink, link_before, link_last, resolve, final_value, make_value, &
                    wide_form, wide_used, grow, m_pure, c_phi, c_wide_call, c_pair, c_lane, c_swap, c_add_subtract, c_quiet, &
                    c_numbers, c_splat, new_operands, operand_from, is_fused, is_rounded, end_kind, to_1, to_2, e_branch, &
                    replace
  use operands, only: places_in, operand_at, resolve_all, count_uses
  use edges, only: sequence, reached_count
  use memory, only: open_memory, are_apart
  use simplify, only: remove_unused
  use processor, only: has_avx2, has_fma, rounds_products, is_arm64
  implicit none
  private
  public :: bundle_operations

  integer, parameter :: longest = 1000, most_in_memory = 200, deepest = 12, most_trees = 60
  ! equal operations, two values as they are, the two exchanged, x*c beside y: (x, y)*(c, 1), multiples of one number: (x, x)*(c, d)
  integer, parameter :: b_equal = 1, b_pair = 2, b_swap = 3, b_scaled = 4, b_multiple = 5
  integer(int64), parameter :: one = 4607182418800017408_int64            ! the bits of 1.0
  integer(int64), parameter :: minus = ishft(1_int64, 63)          ! the bit of the sign
  integer :: width
  logical :: in_loop                                 ! of make_vectors, which has c_quiet behind it

  integer :: bundles_count
  integer, allocatable :: kind(:), low(:), high(:)   ! of each bundle: the values in its lanes
  integer, allocatable :: from_x(:), from_y(:)       ! the bundles with its operands, or 0
  integer, allocatable :: users(:)                   ! bundles that take it in
  integer, allocatable :: made(:)                    ! the value with two lanes

  integer, allocatable :: uses(:)                    ! of each value in the whole procedure
  integer, allocatable :: again(:)                   ! values with one more use because of the present tree
  integer :: again_count = 0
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

contains

  subroutine bundle_operations(is_changed)           ! dominators are known
    logical, intent(out) :: is_changed
    logical :: is_wider
    is_changed = .false.
    if (.not. (has_avx2 .or. is_arm64)) return
    width = 1
    call bundle_blocks(is_changed)
    if (is_changed) wide_used = .true.
    if (.not. is_changed .or. is_arm64) return
    call split_whole_loads()
    call remove_unused()
    width = 2
    call bundle_blocks(is_wider)
  end subroutine bundle_operations

  ! Both parts of a complex number, each in two lanes: one load of the whole number, which a second round can join with the next one
  subroutine split_whole_loads()
    integer :: i, v, w, next
    do i = 1, reached_count
      v = first_of(sequence(i))
      do while (v > 0)
        next = next_of(v)
        if (is_twice(v)) then
          w = next
          do while (w > 0)
            if (has_effect(code_of(w))) exit
            if (is_twice(w)) then
              if (x_of(x_of(w)) == x_of(x_of(v)) .and. abs(n_of(x_of(w)) - n_of(x_of(v))) == 8) exit
            end if
            w = next_of(w)
          end do
          if (w > 0) then
            if (.not. has_effect(code_of(w))) call load_whole(v, w)
          end if
        end if
        v = next
      end do
    end do
  end subroutine split_whole_loads

  function is_twice(v) result(answer)                ! a number from memory in two lanes
    integer, intent(in) :: v
    logical :: answer
    integer :: x, w
    answer = .false.
    if (code_of(v) /= c_pair .or. lanes_of(v) /= 2 .or. n_of(v) /= 0) return
    x = x_of(v)
    if (x /= y_of(v) .or. code_of(x) /= o_load .or. type_of(x) /= t_f64 .or. block_of(x) /= block_of(v)) return
    if (index_of(x) + z_of(x) /= 0) return
    w = x                                            ! nothing is stored between the two
    do while (w > 0 .and. w /= v)
      if (has_effect(code_of(w))) return
      w = next_of(w)
    end do
    answer = w == v
  end function is_twice

  subroutine load_whole(v, w)
    integer, intent(in) :: v, w
    integer :: low, both
    low = x_of(v)
    if (n_of(x_of(w)) < n_of(low)) low = x_of(w)
    both = make_value(o_load, t_f64, (x_of(low)), 0, (n_of(low)))
    lanes_of(both) = 2
    fact_of(both) = fact_of(low)
    call link_before(both, v)
    n_of(v) = 1
    n_of(w) = 1
    if (x_of(v) /= low) n_of(v) = 2
    if (x_of(w) /= low) n_of(w) = 2
    x_of(v) = both
    y_of(v) = both
    x_of(w) = both
    y_of(w) = both
  end subroutine load_whole

  subroutine bundle_blocks(is_changed)
    logical, intent(out) :: is_changed
    integer :: i
    is_changed = .false.
    call grow(bundle_of, values_count + 1)
    call grow(place, values_count + 1)
    call grow(mark, values_count + 1)
    call grow(state, values_count + 1)
    do i = 1, values_count
      bundle_of(i) = 0
      place(i) = 0
      mark(i) = 0
      state(i) = 0
    end do
    marks = 0
    call resolve_all()
    call count_uses(uses)
    call open_memory()
    do i = 1, reached_count
      call bundle_block((sequence(i)), is_changed)
    end do
  end subroutine bundle_blocks

  subroutine bundle_block(b, is_changed)
    integer, intent(in) :: b
    logical, intent(inout) :: is_changed
    integer :: i, k, v, w, trees, step, least
    call list_members(b)
    if (members < 2) return
    bundles_count = 0
    trees = 0
    in_loop = .false.
    if (width == 2) in_loop = goes_on(b)
    do step = 1, 2                                   ! stores first, then what takes long by itself
      do i = 1, members - 1
        v = member(i)
        if (bundle_of(v) > 0 .or. .not. is_start(v, step)) cycle
        do k = i + 1, members
          w = member(k)
          if (bundle_of(w) > 0) cycle
          if (code_of(w) /= code_of(v)) cycle
          if (step == 1 .and. abs(n_of(w) - n_of(v)) /= 8*width) cycle
          if (.not. are_equal(v, w)) cycle
          if (trees == most_trees) exit
          trees = trees + 1
          least = 0
          if (width == 2 .and. .not. in_loop) least = 1                ! c_quiet
          if (code_of(v) == o_divide .or. code_of(v) == o_square_root) least = least + 1   ! its results wait for each other
          if (n_of(w) < n_of(v)) call try_tree(w, v, least)
          if (n_of(w) >= n_of(v)) call try_tree(v, w, least)
          if (bundle_of(v) > 0) exit
        end do
      end do
      if (step == 1 .and. width == 2) call bundle_stored(trees)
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

  ! What two rounds of a loop store at places apart, as dst(4*i): each store takes its half
  subroutine bundle_stored(trees)
    integer, intent(inout) :: trees
    integer :: i, k, v, w
    do i = 1, members - 1
      v = member(i)
      if (bundle_of(v) > 0 .or. .not. is_start(v, 1)) cycle
      do k = i + 1, members
        w = member(k)
        if (bundle_of(w) > 0 .or. .not. is_start(w, 1)) cycle
        if (.not. are_equal((y_of(v)), (y_of(w)))) cycle
        if (trees == most_trees) return
        trees = trees + 1
        call try_tree((y_of(v)), (y_of(w)), width)
        if (bundle_of(y_of(v)) > 0) exit
      end do
    end do
  end subroutine bundle_stored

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
        if (lanes_of(v) >= 2*width) accesses = most_in_memory + 1               ! part of a loop with vectors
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
    if (type_of(v) /= t_f64 .or. lanes_of(v) /= lanes_now()) return
    if (step == 1) answer = code == o_store
    if (step == 2) answer = code == o_divide .or. code == o_square_root .or. is_function(v)
  end function is_start

  function lanes_now() result(count)                 ! as lanes_of: 0 for a single value
    integer :: count
    count = 0
    if (width > 1) count = width
  end function lanes_now

  function is_function(v) result(answer)             ! with a form for several lanes
    integer, intent(in) :: v
    logical :: answer
    integer :: k
    answer = code_of(v) == c_wide_call .and. lanes_of(v) == 2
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
    if (lanes_of(v) /= lanes_now() .or. lanes_of(w) /= lanes_now()) return
    if (code == o_subtract .and. code_of(w) == o_add .and. width == 1) then
      answer = .true.
    else if (code /= code_of(w)) then
      return
    else if (code == o_load .or. code == o_store) then
      answer = x_of(v) == x_of(w) .and. abs(n_of(v) - n_of(w)) == 8*width .and. index_of(v) + index_of(w) + z_of(v) + z_of(w) == 0
    else if (code == o_call .or. code == c_wide_call) then
      if (a_of(v) == a_of(w)) answer = is_function(v) .and. is_function(w)
    else if (code == c_swap) then
      answer = n_of(v) == n_of(w)
    else if (code == c_pair) then
      answer = n_of(v) == n_of(w) .and. n_of(v) > 0
    else if (code == c_add_subtract) then
      answer = .true.
    else
      answer = code == o_add .or. code == o_subtract .or. code == o_multiply .or. code == o_divide .or. code == o_square_root .or. &
               code == o_xor .or. code == o_smaller .or. code == o_larger
      if (answer .and. type_is_real(type_of(v)) .and. (n_of(v) == is_fused .or. n_of(w) == is_fused)) answer = .false.
      if (answer .and. code == o_multiply) answer = (n_of(v) == is_rounded) .eqv. (n_of(w) == is_rounded)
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
    do k = 1, places_in(v)
      answer = finds((operand_at(v, k)), w)
      if (answer) return
    end do
  end function finds

  ! ------ Trees of bundles

  subroutine try_tree(v, w, least)                   ! least: the gain has to be larger
    integer, intent(in) :: v, w, least
    integer :: before, k
    before = bundles_count
    again_count = 0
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
    do k = 1, again_count
      uses(again(k)) = uses(again(k)) - 1
    end do
  end subroutine try_tree

  subroutine use_again(v)                            ! only if the tree stays
    integer, intent(in) :: v
    uses(v) = uses(v) + 1
    again_count = again_count + 1
    call grow(again, again_count)
    again(again_count) = v
  end subroutine use_again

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
    if (depth <= deepest .and. width == 1) then
      x = common_factor(v, w)
      if (x > 0) then
        do k = bundles_count, max(1, bundles_count - 40), -1
          if (kind(k) == b_multiple .and. low(k) == v .and. high(k) == w) return
        end do
        k = new_bundle(b_multiple, v, w)
        part = bundle(x, x, depth + 1)
        from_x(k) = part
        users(part) = users(part) + 1
        return
      end if
    end if
    if (depth > deepest .or. .not. are_equal(v, w)) then
      if (depth <= deepest .and. width == 1) then
        do k = bundles_count, max(1, bundles_count - 40), -1
          if (kind(k) == b_scaled .and. low(k) == v .and. high(k) == w) return
        end do
        x = scaled_part(v, w)
        y = w
        if (x == 0) then
          x = v
          y = scaled_part(w, v)
        end if
        if (x > 0 .and. y > 0) then
          if (x /= v .and. uses(v) > 1) call use_again(x)     ! the single -x stays for the others
          if (y /= w .and. uses(w) > 1) call use_again(y)
          k = new_bundle(b_scaled, v, w)
          if (x == v) from_y(k) = -1                 ! the constant belongs to w
          part = bundle(x, y, depth + 1)
          from_x(k) = part
          users(part) = users(part) + 1
          return
        end if
      end if
      do k = bundles_count, max(1, bundles_count - 40), -1
        if (kind(k) == b_pair .and. low(k) == v .and. high(k) == w) return
      end do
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
    call find_operands(v, x, y)
    call find_operands(w, other_x, other_y)
    if (code_of(v) == code_of(w) .and. (are_turned(x, other_x) .and. .not. are_turned(other_y, y) .or. &
        are_turned(y, other_y) .and. .not. are_turned(other_x, x)) .and. .not. can_fuse(v, x, y)) then
      part = bundle(w, v, depth)                     ! turned once behind the operation instead of each operand in front of it
      k = new_bundle(b_swap, v, w)
      from_x(k) = part
      users(part) = users(part) + 1
      return
    end if
    k = new_bundle(b_equal, v, w)
    bundle_of(v) = k
    bundle_of(w) = k
    if (code_of(v) == o_load) return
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

  ! A product that a sum can take in, unless it has to be turned in between. One factor is the same in each round of a loop, so that
  ! its lanes are put in order before it
  function can_fuse(v, x, y) result(answer)
    integer, intent(in) :: v, x, y
    logical :: answer
    answer = .false.
    if (code_of(v) /= o_multiply .or. .not. has_fma) return
    if (rounds_products .or. n_of(v) == is_rounded .or. x == 0 .or. y == 0) return
    answer = place(x) == 0 .or. place(y) == 0
  end function can_fuse

  function are_turned(v, w) result(answer)           ! a bundle has w in the low lane and v in the high one
    integer, intent(in) :: v, w
    logical :: answer
    integer :: k
    answer = .false.
    if (v == 0 .or. w == 0 .or. v == w) return
    k = bundle_of(v)
    if (k > 0) answer = low(k) == w .and. high(k) == v
  end function are_turned

  ! v and w are multiples of x by constants. One of them can be x itself
  function common_factor(v, w) result(x)
    integer, intent(in) :: v, w
    integer :: x, y
    x = 0
    if (v == 0 .or. w == 0) return
    if (type_of(v) /= t_f64 .or. type_of(w) /= t_f64 .or. lanes_of(v) > 0 .or. lanes_of(w) > 0) return
    if (bundle_of(v) > 0 .or. bundle_of(w) > 0) return
    x = factor_of(v)
    y = factor_of(w)
    if (x == 0 .and. y == 0) return
    if (x == 0) x = v
    if (y == 0) y = w
    if (x /= y .or. x == 0) x = 0
  end function common_factor

  function factor_of(v) result(x)                    ! v = x*constant in this block, 0: it is something else
    integer, intent(in) :: v
    integer :: x
    x = 0
    if (place(v) == 0) return
    if (code_of(v) == o_negate) x = x_of(v)
    if (code_of(v) /= o_multiply) return
    if (code_of(y_of(v)) == o_constant) x = x_of(v)
  end function factor_of

  function constant_factor(v) result(n)              ! of v = x*constant or v = -x
    integer, intent(in) :: v
    integer(int64) :: n
    n = ior(one, minus)
    if (code_of(v) == o_multiply) n = n_of(y_of(v))
  end function constant_factor

  function multiple(v, x) result(n)                  ! the constant with v = x*n
    integer, intent(in) :: v, x
    integer(int64) :: n
    n = one
    if (v /= x) n = constant_factor(v)
  end function multiple

  ! v = x*c that only the bundle needs, beside w that is no such product, and x is w or an equal operation. x = 0: no
  function scaled_part(v, w) result(x)
    integer, intent(in) :: v, w
    integer :: x
    x = 0
    if (v == 0 .or. w == 0) return
    if (place(v) == 0 .or. code_of(v) /= o_multiply .and. code_of(v) /= o_negate .or. &
        type_of(v) /= t_f64 .or. type_of(w) /= t_f64) return
    if (uses(v) /= 1 .and. code_of(v) /= o_negate .or. bundle_of(v) > 0 .or. lanes_of(v) > 0 .or. lanes_of(w) > 0) return
    if (code_of(v) == o_multiply) then
      if (code_of(y_of(v)) /= o_constant .or. n_of(v) == is_fused) return
    end if
    x = x_of(v)
    if (x == w) return
    if (.not. are_equal(x, w)) x = 0
  end function scaled_part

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
    if (width == 1 .and. n == 0) then
      if (common_factor(v, w) > 0) n = 6             ! one register serves all multiples
    end if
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
      if (kind(k) == b_scaled .or. kind(k) == b_multiple) cycle       ! one product for one
      if (kind(k) /= b_equal) then
        if (are_constants((low(k)), (high(k)))) cycle
        if (in_loop .and. low(k) == high(k) .and. place(low(k)) == 0) cycle                    ! made once in front of the loop
        gain = gain - 1
        cycle
      end if
      code = code_of(low(k))
      gain = gain + 1
      if (code == o_divide) gain = gain + 1
      if (code == o_square_root) gain = gain + 2
      if (code == o_call .or. code == c_wide_call) gain = gain + 20
      if (code == o_store) cycle
      if (uses(high(k)) > users(k)) gain = gain - 1  ! also needed alone. The low lane is there without an instruction
    end do
  end function gain_of

  function are_constants(v, w) result(answer)        ! one load gives both
    integer, intent(in) :: v, w
    logical :: answer
    answer = code_of(v) == o_constant .and. code_of(w) == o_constant
    if (code_of(v) /= c_pair .or. code_of(w) /= c_pair) return
    answer = code_of(x_of(v)) == o_constant .and. code_of(y_of(v)) == o_constant .and. &
             code_of(x_of(w)) == o_constant .and. code_of(y_of(w)) == o_constant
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
    do k = 1, places_in(v)
      call place_value((operand_at(v, k)))
    end do
    if (.not. touches_memory(v)) return
    do k = 1, accesses
      w = access(k)
      if (w == v .or. .not. is_possible) return
      if (code_of(v) == o_load .and. code_of(w) == o_load) cycle
      if (is_placed(w)) cycle
      if (bundle_of(v) > 0 .and. bundle_of(v) == bundle_of(w)) cycle      ! two stores side by side
      if (code_of(w) == o_store .and. (code_of(v) == o_load .or. code_of(v) == o_store)) then
        if (are_apart(w, v, 0)) cycle
      else if (code_of(v) == o_store .and. code_of(w) == o_load) then
        if (are_apart(v, w, 0)) cycle
      end if
      call place_value(w)
    end do
  end subroutine place_needs

  function is_placed(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    integer :: w
    w = v
    if (bundle_of(v) > 0) w = low(bundle_of(v))
    answer = state(w) == 2
  end function is_placed

  ! ------ The block as it will be

  subroutine write_block(b)
    integer, intent(in) :: b
    integer :: i, v, w, k, last
    logical :: is_loud                               ! the upper halves are in use
    do i = 1, members
      call unlink((member(i)))
    end do
    last = 0
    if (width == 2) then
      do i = 1, ordered
        if (bundle_of(new_order(i)) > 0) last = i
      end do
    end if
    is_loud = .false.
    do i = 1, ordered
      v = new_order(i)
      k = bundle_of(v)
      if (k == 0) then
        call resolve(v)
        if (is_loud .and. leaves_procedure(v)) then
          call make_quiet(b)
          is_loud = i < last                         ! registers that return from memory
        end if
        call link_last(b, v)
        cycle
      end if
      w = value_of(b, k)
      is_loud = width == 2
      if (code_of(v) /= o_store) then
        if (uses(low(k)) > users(k)) call take_lane(b, w, 0, (low(k)))
        if (uses(high(k)) > users(k)) call take_lane(b, w, 1, (high(k)))
      end if
      if (i == last .and. .not. in_loop) then
        call make_quiet(b)
        is_loud = .false.
      end if
    end do
  end subroutine write_block

  function goes_on(b) result(answer)                 ! a loop from vectors.f90, which has c_quiet behind it
    integer, intent(in) :: b
    logical :: answer
    integer :: v, behind
    answer = .false.
    if (end_kind(b) /= e_branch) return
    behind = to_1(b)
    if (behind == b) behind = to_2(b)
    if (to_1(b) /= b .and. to_2(b) /= b) return
    v = first_of(behind)
    do while (v > 0 .and. .not. answer)
      answer = code_of(v) == c_quiet
      v = next_of(v)
    end do
  end function goes_on

  function leaves_procedure(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = code_of(v) == o_call .or. code_of(v) == o_call_address .or. code_of(v) == c_wide_call .or. &
             code_of(v) == o_copy_memory .or. code_of(v) == o_clear_memory
  end function leaves_procedure

  subroutine make_quiet(b)
    integer, intent(in) :: b
    integer :: q
    q = make_value(c_quiet, t_i32, 0, 0, 0_int64)
    call link_last(b, q)
  end subroutine make_quiet

  subroutine take_lane(b, w, lane, v)
    integer, intent(in) :: b, w, lane, v
    integer :: s
    s = make_value(c_lane, t_f64, w, 0, int(lane, int64))
    lanes_of(s) = lanes_now()
    call link_last(b, s)
    call replace(v, s)
  end subroutine take_lane

  recursive function value_of(b, k) result(w)
    integer, intent(in) :: b, k
    integer :: w, v, x, y, code
    integer(int64) :: n
    w = made(k)
    if (w > 0) return
    v = low(k)
    x = 0
    y = 0
    if (kind(k) == b_pair) then
      w = final_value((high(k)))
      if (width == 2 .and. are_constants(v, (high(k)))) then
        y = new_operands(4)
        operand(y) = x_of(v)
        operand(y + 1) = y_of(v)
        operand(y + 2) = x_of(w)
        operand(y + 3) = y_of(w)
        do x = y, y + 3
          operand_from(x) = 0
        end do
        w = make_value(c_numbers, t_f64, y, 4, 0_int64)
      else if (is_doubled(final_value(v), 1) .and. is_doubled(w, 2) .and. x_of(final_value(v)) == x_of(w)) then
        w = make_value(c_swap, t_f64, (x_of(w)), 0, 3_int64)
      else
        w = make_value(c_pair, t_f64, final_value(v), w, 0_int64)
        if (width == 2 .and. x_of(w) == y_of(w) .and. code_of(x_of(w)) == c_pair) then
          x = x_of(w)
          if (x_of(x) == y_of(x) .and. n_of(x) == 0) w = make_value(c_splat, t_f64, (x_of(x)), 0, 0_int64)
        end if
      end if
    else if (kind(k) == b_scaled) then
      x = value_of(b, (from_x(k)))
      if (from_y(k) == 0) then
        y = make_value(o_constant, t_f64, 0, 0, constant_factor(v))
        call link_last(b, y)
        w = make_value(o_constant, t_f64, 0, 0, one)
      else
        y = make_value(o_constant, t_f64, 0, 0, one)
        call link_last(b, y)
        w = make_value(o_constant, t_f64, 0, 0, constant_factor((high(k))))
      end if
      call link_last(b, w)
      w = product_of(b, x, y, w)
    else if (kind(k) == b_multiple) then
      x = value_of(b, (from_x(k)))
      w = low(from_x(k))
      y = make_value(o_constant, t_f64, 0, 0, multiple(v, w))
      call link_last(b, y)
      w = make_value(o_constant, t_f64, 0, 0, multiple((high(k)), w))
      call link_last(b, w)
      w = product_of(b, x, y, w)
    else
      if (from_x(k) > 0) x = value_of(b, (from_x(k)))
      if (from_y(k) > 0) y = value_of(b, (from_y(k)))
      code = code_of(v)
      if (kind(k) == b_swap) then
        n = 0
        if (width == 2) n = 1                        ! both halves of the register
        w = make_value(c_swap, t_f64, x, 0, n)
      else if (code == o_load .or. code == o_store) then
        w = make_value(code, t_f64, final_value(x_of(v)), y, n_of(v))
        if (fact_of(v) == fact_of(high(k))) fact_of(w) = fact_of(v)
      else if (code == o_call) then
        w = make_value(c_wide_call, t_f64, x, y, 0_int64)
        a_of(w) = wide_form((a_of(v)), lanes_of_call())
      else
        if (code_of(high(k)) /= code) code = c_add_subtract
        n = 0
        if (width == 2) n = n_of(v)
        w = make_value(code, t_f64, x, y, n)
        if (code == c_wide_call) a_of(w) = a_of(v)
      end if
    end if
    if (code_of(w) == o_multiply) then
      if (code_of(v) == o_multiply .and. n_of(v) == is_rounded) n_of(w) = is_rounded
      if (code_of(high(k)) == o_multiply .and. n_of(high(k)) == is_rounded) n_of(w) = is_rounded
    end if
    lanes_of(w) = 2*width
    call link_last(b, w)
    made(k) = w
  end function value_of

  function is_doubled(v, half) result(answer)        ! twice the number in lane half - 1 of two
    integer, intent(in) :: v, half
    logical :: answer
    answer = .false.
    if (width /= 2 .or. code_of(v) /= c_pair) return
    if (n_of(v) == half .and. x_of(v) == y_of(v)) answer = lanes_of(x_of(v)) == 2
  end function is_doubled

  function product_of(b, x, y, z) result(w)          ! the lanes x times the constants (y, z)
    integer, intent(in) :: b, x, y, z
    integer :: w, both, code, low_part, high_part
    code = o_multiply
    low_part = y
    high_part = z
    if (ior(n_of(y), minus) == ior(one, minus) .and. ior(n_of(z), minus) == ior(one, minus)) then
      code = o_xor                                   ! only signs change
      low_part = sign_of(b, y)
      high_part = sign_of(b, z)
    end if
    both = make_value(c_pair, t_f64, low_part, high_part, 0_int64)
    lanes_of(both) = 2
    call link_last(b, both)
    w = make_value(code, t_f64, x, both, 0_int64)
  end function product_of

  function sign_of(b, x) result(w)                   ! of the constant x, as the only bit
    integer, intent(in) :: b, x
    integer :: w
    w = make_value(o_constant, t_f64, 0, 0, iand(n_of(x), minus))
    call link_last(b, w)
  end function sign_of

end module bundles
