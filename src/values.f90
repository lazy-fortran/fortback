! A procedure as numbered values, blocks and edges (SSA form). The passes of the optimiser change it, see docs/optimiser.md.
!
! Everything known about value v stands in arrays at place v, the same for block b. Nothing is an address, and the arrays are used
! again for the next procedure.
module values
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: code_list, type_bytes, type_is_real, type_is_signed, t_none, t_i32, t_i64, t_u64, t_u8, t_u16, t_u32, &
                o_procedure, o_end_procedure, o_constant, o_address, o_procedure_address, o_local, o_parameter, o_load, &
                o_store, o_assign, o_duplicate, o_discard, o_add, o_multiply, o_and, o_or, o_xor, o_shift_left, o_shift_right, &
                o_negate, o_equal, o_not_equal, o_greater_equal, o_convert, o_call, o_call_address, o_return, o_block, o_loop, &
                o_if, o_else, o_end, o_branch, o_branch_if, o_label, o_jump, o_switch, o_case, o_copy_memory, o_clear_memory, &
                o_square_root, o_variable, o_mark, o_take, o_release, o_fence, o_object, o_vectors, o_elsewhere, o_shared, &
                o_any_order, o_pure, o_candidate, o_one_rounding, o_rounded, o_distant, o_nest, o_subtract, o_leading_zeros, &
                o_multiply_high, o_smaller, o_larger, o_less, o_greater, o_spares, o_changes, o_waits
  use processor, only: is_arm64
  implicit none
  private
  public :: stands_before
  public :: m_mark, m_complete_mark, m_take, m_release, m_pure, is_fused, is_rounded, is_waiting, add_variable, wide_form
  public :: is_distant
  public :: lanes_of, wide_name, wide_used, rare_used, c_splat, c_reduce, c_wide, c_quiet, c_fused, c_wide_call, c_second
  public :: f_always, f_itself, c_given, c_pair, c_lane, c_swap, c_add_subtract, c_numbers, c_rare, c_by_lane
  public :: c_phi, c_bits, c_select, e_none, e_jump, e_branch, e_switch, e_return
  public :: values_count, code_of, type_of, x_of, y_of, z_of, index_of, scale_of, n_of, a_of, block_of, next_of, before_of, &
            same_as
  public :: operand, operand_from, operands
  public :: block_count, first_of, last_of, end_kind, end_value, end_type, to_1, to_2, case_first, case_count, case_number, &
            case_to, case_total
  public :: variable_is_shared, has_sparing, changed
  public :: returns_twice, order, order_count, is_reached, variables, variable_offset, variable_bytes, own_bytes, &
            frame_bytes
  public :: open_inlining, close_inlining, read_procedure, expand_calls, has_late_calls, make_value, &
            link_last, link_first, link_before, unlink, final_value, new_block, take_end, grow, grow_long, only_variable_at, &
            whole_type, need_value_room, replace, pass_uses
  public :: fact_of, fact_scope, fact_object, fact_outside, fact_base, fact_bytes, scope_start, joined_to, final_block
  public :: s_all, s_own, s_nothing, facts, add_fact, scopes
  public :: is_pure, has_effect, has_list, resolve, new_operands, class_of, is_commutative, is_constant, is_short

  integer, parameter :: c_phi = 160, c_bits = 161, c_select = 162    ! above all those of the IR
  integer, parameter :: c_splat = 163, c_reduce = 164, c_wide = 165, c_quiet = 166, c_fused = 167
  integer, parameter :: c_wide_call = 168, c_second = 169
  integer, parameter :: c_pair = 170, c_lane = 171, c_swap = 172, c_add_subtract = 173, c_numbers = 174, c_rare = 175
  integer, parameter :: c_given = 176, c_by_lane = 177
  ! c_bits: the same bits as another type of this size
  ! c_given: parameter a, only as the first values of the first block. n = 1: as each procedure gets it, 0: the procedure has its
  ! numbers in registers for real ones

  integer(int64), parameter :: m_mark = 1, m_complete_mark = 2, m_take = 3, m_release = 4      ! n of a call, otherwise 0. With
  ! the other sign it changes the record of the thread in the sight of this procedure, and nothing else
  integer(int64), parameter :: is_rounded = 4        ! a product in parentheses: a sum does not take it in
  integer, parameter :: is_waiting = 1               ! a_of of such a product: only because its sum waits for the last one
  integer(int64), parameter :: is_fused = 2          ! a product and its sum: they must get one rounding
  integer(int64), parameter :: m_pure = 5            ! its result depends only on its operands

  ! x, y, z are the operands. Load and store: x + index*scale + n is the address, y the value. Convert and c_bits: a is the type
  ! before. c_select: x if z is not 0, otherwise y. Calls and c_phi: x is the first of y places in operand, z the address for
  ! call_address. Copy: x to, y from, z bytes
  !
  ! Values with several lanes, see vectors.f90: lanes_of is their number, the type that of one lane. A comparison has all bits of a
  ! lane or none. c_splat: x in all lanes. c_reduce: operation n of all lanes of x. c_wide: 2 if the processor has the instructions.
  ! c_quiet: none of them follow
  !
  ! c_wide_call: the procedure a for all lanes of x and y, or for one number, that wide_form gives.
  ! c_second: directly behind the call x of a function with two results, the second one.
  ! c_fused, also with several lanes: x*y + z with one rounding. n = 1: -x*y + z, 2: x*y - z,
  ! 3: x*y - z in the low lane, x*y + z in the high one, 4: z minus the product of x and lane 1 of y there, z plus that with lane 0,
  ! 5: these signs exchanged. In 4 and 5 only lane 1 of x counts. c_by_lane: x times lane 0 of y. Both exist on ARM64. 6: -x*y - z,
  ! on ARM64 only for one number. 7 and 8: as 0 and 1, but lane 0 of y for all lanes of x, only on ARM64
  !
  ! c_rare, also with several lanes: x, or the function a of y if z is not 0. n = 1: if z is 0. The function keeps all registers
  !
  ! Values with two lanes, see bundles.f90. c_pair: the numbers x and y, or two halves. n = 1, 2: beside each other lane 0 or 1 of
  ! each 16 bytes of x and y. c_lane: lane n of x as a number. c_swap: the lanes of x exchanged, n = 1: its halves, 2: the two lanes
  ! in the middle of four, 3: the two of x, each twice. c_add_subtract: x - y in the low lane, x + y in the high one
  integer :: values_count
  integer :: pure_count = 0                          ! functions of this program with a form for several lanes
  integer :: pure_name(80), pure_wide(80), pure_lanes(80)
  integer, parameter :: f_rare = -3, f_always = -4   ! in place of a number of lanes: a call of it is c_rare, or its operations
  integer, parameter :: f_itself = -5                ! and the procedure around it has its numbers in registers
  integer, allocatable :: code_of(:), type_of(:), x_of(:), y_of(:), z_of(:), index_of(:), scale_of(:), a_of(:)
  integer(int64), allocatable :: n_of(:)
  integer, allocatable :: lanes_of(:)                ! 0: an ordinary value
  integer, allocatable :: is_distant(:)              ! 1: a number of bytes that is rarely the size of an element
  integer :: wide_name                               ! of the procedure that tells what the processor has, 0: none
  logical :: wide_used                               ! there are values with lanes
  logical :: rare_used                               ! and c_rare
  logical :: has_late_calls = .false., is_expanding = .false.          ! of functions whose operations follow later
  integer(int64) :: expanded = 0                     ! m_take and the like: what the call does that they replace now
  integer :: cut_kind, cut_value, cut_to_1, cut_to_2           ! the end of the block that expand_calls has opened
  integer, allocatable :: block_of(:), next_of(:), before_of(:)        ! 0: in no block
  integer, allocatable :: same_as(:)                 ! the value that has taken the place of this one, or 0
  logical, public :: has_replaced = .true.           ! some operand can have a replacement
  integer, allocatable :: operand(:), operand_from(:)                  ! operand_from: the block before, for c_phi
  integer :: operands

  ! What the program says about the memory of a load or store, 0: nothing. A copy has the fact about its source in a_of. As long as
  ! a scope lasts, that is one run of a procedure, no byte of one object that changes belongs to another object. If the procedure is
  ! read in place of its call, the next fact tells the same for the procedure around it
  integer, allocatable :: fact_of(:)                 ! of each value
  integer :: facts
  logical, allocatable :: fact_waited(:)             ! see s_waiting
  logical :: has_waiting                             ! facts, see s_waiting
  integer, allocatable :: fact_scope(:), fact_outside(:)
  integer, allocatable :: fact_object(:)
  integer, allocatable :: fact_base(:), fact_bytes(:)          ! behind this address so many bytes exist
  integer, parameter :: s_all = 1, s_own = 2         ! parts of an object that have memory of their own. The procedure itself

  ! An address that a local variable keeps has the fact of what was stored there. This is only known when all stores are read, so a
  ! load gets a fact that waits, with the variable as its object
  integer, parameter :: s_waiting = -1, s_nothing = 0
  integer, allocatable :: kept_fact(:), waiting_fact(:)        ! of each variable. kept_fact: 0 no store so far, -1 different ones
  integer :: scopes
  integer, allocatable :: scope_start(:)             ! a block
  integer, allocatable :: joined_to(:)               ! the block that has taken what stood in this one, or 0

  integer, parameter :: e_none = 0, e_jump = 1, e_branch = 2, e_switch = 3, e_return = 4
  integer :: block_count
  integer, allocatable :: first_of(:), last_of(:)    ! values of the block
  integer, allocatable :: end_kind(:), end_value(:)  ! how it ends, the condition or result
  integer, allocatable :: end_type(:)                ! of the result
  integer, allocatable :: to_1(:), to_2(:)           ! next blocks: if the condition holds, else. Switch: to_1 without a case
  integer, allocatable :: case_first(:), case_count(:)
  integer(int64), allocatable :: case_number(:)
  integer, allocatable :: case_to(:)
  integer :: case_total
  integer, allocatable :: order(:)                   ! the blocks as they stand in the program
  integer :: order_count
  logical, allocatable :: is_reached(:)

  ! Local memory. Behind a new variable, local n means it if n lies within
  integer :: variables
  integer(int64), allocatable :: variable_offset(:), variable_bytes(:)
  logical :: has_sparing                             ! calls of this procedure say what they leave alone, see read_sparing
  integer :: changes
  integer, allocatable :: changed(:)
  logical, allocatable :: variable_is_shared(:)      ! procedures inside reach it through the address of the whole local memory
  integer, allocatable :: known(:)                   ! variables that have not ended, by rising offset
  integer :: known_count
  integer(int64) :: own_bytes                        ! of the frame without the procedures that are read in place of their calls
  integer(int64) :: frame_bytes
  logical :: returns_twice                           ! it calls the procedure that works as setjmp: all variables stay in memory

  ! Small procedures are read in place of their call. For each name: its operation o_procedure in the list, and if it is small and
  ! simple enough
  integer :: readings = 0                            ! so many programs had their procedures looked up here
  integer :: judged_reading = 0                      ! the one that fitness is for
  integer, allocatable :: procedure_at(:), fitness(:), calls_of(:)
  logical :: knows_procedures = .false.
  integer, parameter :: f_unknown = 0, f_bad = 1, f_good = 2, f_straight = 3      ! straight: without branches and calls
  integer, parameter :: always_length = 20, straight_length = 60, local_length = 100, loop_length = 200, single_length = 1000
  integer, parameter :: deepest = 8, most_values = 20000, most_kept = 60
  integer(int64), parameter :: largest_frame = 4096
  integer :: level                                   ! of procedures within procedures now
  integer :: inside(deepest)                         ! their names
  integer :: scope_at(deepest + 1), nest_at(deepest + 1)       ! their scopes, the whole one first, and how many others are around each
  integer :: object_nest                             ! the same of the procedure to which the next object belongs, -1: to this one
  integer :: given                                   ! place of the values of the present one in given_value, first parameter 0
  integer, allocatable :: given_value(:), given_fact(:)
  integer :: scope                                   ! of the present one
  integer :: given_count
  integer(int64) :: local_base, result_place         ! of its local memory and its result in the frame
  integer :: return_nest

  ! State of the reader
  integer :: here                                    ! the block that is written
  integer, allocatable :: stack(:), stack_fact(:)
  integer :: popped                                  ! the fact about the value taken last
  integer :: depth
  integer :: nested
  integer, allocatable :: nest_code(:), nest_start(:), nest_end(:), nest_depth(:), nest_type(:), nest_test(:), &
                          nest_last(:), nest_value(:)
  integer, allocatable :: label_block(:)
  integer :: labels, label_shift                     ! of all procedures read here. The shift is that of the present one
  logical :: is_correct
  integer, parameter :: longest_test = 30            ! operations of a loop's test that are written twice

contains

  ! ------ Room

  subroutine grow(a, count)                          ! room for count elements, the old ones stay
    integer, allocatable, intent(inout) :: a(:)
    integer, intent(in) :: count
    integer, allocatable :: larger(:)
    integer :: i
    if (.not. allocated(a)) then
      allocate (a(max(count, 256)))
      return
    end if
    if (size(a) >= count) return
    allocate (larger(2*count))
    do i = 1, size(a)
      larger(i) = a(i)
    end do
    call move_alloc(larger, a)
  end subroutine grow

  subroutine grow_long(a, count)
    integer(int64), allocatable, intent(inout) :: a(:)
    integer, intent(in) :: count
    integer(int64), allocatable :: larger(:)
    integer :: i
    if (.not. allocated(a)) then
      allocate (a(max(count, 256)))
      return
    end if
    if (size(a) >= count) return
    allocate (larger(2*count))
    do i = 1, size(a)
      larger(i) = a(i)
    end do
    call move_alloc(larger, a)
  end subroutine grow_long

  subroutine need_value_room(count)
    integer, intent(in) :: count
    if (allocated(code_of)) then
      if (size(code_of) >= count) return
    end if
    call grow(code_of, count)
    call grow(type_of, count)
    call grow(x_of, count)
    call grow(y_of, count)
    call grow(z_of, count)
    call grow(index_of, count)
    call grow(scale_of, count)
    call grow(a_of, count)
    call grow_long(n_of, count)
    call grow(block_of, count)
    call grow(next_of, count)
    call grow(before_of, count)
    call grow(same_as, count)
    call grow(fact_of, count)
    call grow(lanes_of, count)
    call grow(is_distant, count)
  end subroutine need_value_room

  ! ------ Values

  function make_value(code, type, x, y, n) result(v) ! in no block yet
    integer, intent(in) :: code, type, x, y
    integer(int64), intent(in) :: n
    integer :: v, new_code, new_type, new_x, new_y
    integer(int64) :: new_n
    new_code = code                                  ! the arguments can be elements of the arrays, which now can move
    new_type = type
    new_x = x
    new_y = y
    new_n = n
    values_count = values_count + 1
    v = values_count
    if (v > size(code_of)) call need_value_room(v)
    code_of(v) = new_code
    type_of(v) = new_type
    x_of(v) = new_x
    y_of(v) = new_y
    z_of(v) = 0
    index_of(v) = 0
    scale_of(v) = 1
    a_of(v) = 0
    n_of(v) = new_n
    block_of(v) = 0
    next_of(v) = 0
    before_of(v) = 0
    same_as(v) = 0
    fact_of(v) = 0
    lanes_of(v) = 0
    is_distant(v) = 0
  end function make_value

  subroutine link_last(b, v)
    integer, intent(in) :: b, v
    block_of(v) = b
    before_of(v) = last_of(b)
    next_of(v) = 0
    if (last_of(b) > 0) next_of(last_of(b)) = v
    if (last_of(b) == 0) first_of(b) = v
    last_of(b) = v
  end subroutine link_last

  subroutine link_first(b, v)
    integer, intent(in) :: b, v
    block_of(v) = b
    next_of(v) = first_of(b)
    before_of(v) = 0
    if (first_of(b) > 0) before_of(first_of(b)) = v
    if (first_of(b) == 0) last_of(b) = v
    first_of(b) = v
  end subroutine link_first

  subroutine link_before(v, place)                   ! place: another value
    integer, intent(in) :: v, place
    integer :: b
    b = block_of(place)
    if (before_of(place) == 0) then
      call link_first(b, v)
      return
    end if
    block_of(v) = b
    next_of(v) = place
    before_of(v) = before_of(place)
    next_of(before_of(place)) = v
    before_of(place) = v
  end subroutine link_before

  subroutine unlink(v)
    integer, intent(in) :: v
    integer :: b
    b = block_of(v)
    if (b == 0) return
    if (before_of(v) > 0) next_of(before_of(v)) = next_of(v)
    if (before_of(v) == 0) first_of(b) = next_of(v)
    if (next_of(v) > 0) before_of(next_of(v)) = before_of(v)
    if (next_of(v) == 0) last_of(b) = before_of(v)
    block_of(v) = 0
  end subroutine unlink

  subroutine replace(v, w)                           ! by w. The operands follow with resolve
    integer, intent(in) :: v, w
    if (v == w) return
    call pass_uses(v, w)
    if (block_of(v) > 0) call unlink(v)
  end subroutine replace

  subroutine pass_uses(v, w)                         ! the same for a v that stays in its block or stands in none
    integer, intent(in) :: v, w
    same_as(v) = w
    has_replaced = .true.
  end subroutine pass_uses

  function final_value(v) result(w)                  ! behind all replacements
    integer, intent(in) :: v
    integer :: w, k, next
    w = v
    if (v == 0) return
    do while (same_as(w) > 0)
      w = same_as(w)
    end do
    k = v
    do while (same_as(k) > 0)                        ! the way becomes short
      next = same_as(k)
      if (next /= w) same_as(k) = w
      k = next
    end do
  end function final_value

  function new_operands(count) result(first)
    integer, intent(in) :: count
    integer :: first
    first = operands + 1
    operands = operands + count
    call grow(operand, operands)
    call grow(operand_from, operands)
  end function new_operands

  function is_pure(code) result(answer)              ! only a function of its operands
    integer, intent(in) :: code
    logical :: answer
    answer = code == o_constant .or. (code >= o_address .and. code <= o_parameter) .or. &
             (code >= o_add .and. code <= o_convert) .or. code == o_square_root .or. code == c_bits .or. &
             code == o_leading_zeros .or. code == o_multiply_high .or. code == o_smaller .or. code == o_larger .or. &
             code == c_select .or. code == c_rare .or. (code >= c_pair .and. code <= c_add_subtract)
  end function is_pure

  function has_effect(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code == o_store .or. code == o_call .or. code == o_call_address .or. code == o_copy_memory .or. &
             code == o_clear_memory .or. code == o_fence .or. code == c_quiet
  end function has_effect

  function has_list(code) result(answer)             ! its operands stand in operand
    integer, intent(in) :: code
    logical :: answer
    answer = code == c_phi .or. code == o_call .or. code == o_call_address .or. code == c_numbers
  end function has_list

  subroutine resolve(v)                              ! operands behind all replacements
    integer, intent(in) :: v
    integer :: k
    if (has_list(code_of(v))) then
      do k = x_of(v), x_of(v) + y_of(v) - 1
        call pass_replaced(operand(k))
      end do
    else
      call pass_replaced(x_of(v))
      call pass_replaced(y_of(v))
    end if
    call pass_replaced(z_of(v))
    call pass_replaced(index_of(v))
  end subroutine resolve

  subroutine pass_replaced(v)
    integer, intent(inout) :: v
    if (v == 0) return
    if (same_as(v) > 0) v = final_value(v)
  end subroutine pass_replaced

  function is_commutative(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code == o_add .or. code == o_multiply .or. code == o_and .or. code == o_or .or. code == o_xor .or. &
             code == o_equal .or. code == o_not_equal
  end function is_commutative

  function is_constant(v) result(answer)
    integer, intent(in) :: v
    logical :: answer
    answer = .false.
    if (v > 0) answer = code_of(v) == o_constant
  end function is_constant

  function is_short(n) result(answer)                ! 32 bits with sign are enough
    integer(int64), intent(in) :: n
    logical :: answer
    answer = n >= -2147483647 .and. n <= 2147483647
  end function is_short

  function class_of(type) result(class)              ! 1: number in 32 bits, 2: in 64, 3 and 4: real
    integer, intent(in) :: type
    integer :: class
    class = 1
    if (type_bytes(type) == 8) class = 2
    if (type_is_real(type)) class = class + 2
  end function class_of

  ! ------ Blocks

  function new_block() result(b)
    integer :: b
    block_count = block_count + 1
    b = block_count
    call grow(first_of, b)
    call grow(last_of, b)
    call grow(end_kind, b)
    call grow(end_value, b)
    call grow(end_type, b)
    call grow(to_1, b)
    call grow(to_2, b)
    call grow(case_first, b)
    call grow(case_count, b)
    call grow(joined_to, b)
    joined_to(b) = 0
    first_of(b) = 0
    last_of(b) = 0
    end_kind(b) = e_none
    end_value(b) = 0
    end_type(b) = t_none
    to_1(b) = 0
    to_2(b) = 0
    case_first(b) = 0
    case_count(b) = 0
  end function new_block

  subroutine start_block(b)
    integer, intent(in) :: b
    here = b
    order_count = order_count + 1
    call grow(order, order_count)
    order(order_count) = b
  end subroutine start_block

  subroutine end_block(kind, value, first, second)
    integer, intent(in) :: kind, value, first, second
    end_kind(here) = kind
    end_value(here) = value
    to_1(here) = first
    to_2(here) = second
  end subroutine end_block

  ! ------ Reading

  subroutine push(v)
    integer, intent(in) :: v
    depth = depth + 1
    call grow(stack, depth)
    call grow(stack_fact, depth)
    stack(depth) = v
    stack_fact(depth) = 0
  end subroutine push

  subroutine push_address(v, fact)
    integer, intent(in) :: v, fact
    call push(v)
    stack_fact(depth) = fact
  end subroutine push_address

  function pop() result(v)
    integer :: v
    v = pop_place()
    call note_other_use(v)
  end function pop

  function pop_place() result(v)                     ! for a load or store there, or to push it again
    integer :: v
    v = 0
    popped = 0
    if (depth == 0) then
      is_correct = .false.
      return
    end if
    v = stack(depth)
    popped = stack_fact(depth)
    depth = depth - 1
  end function pop_place

  function add_value(code, type, x, y, n) result(v)
    integer, intent(in) :: code, type, x, y
    integer(int64), intent(in) :: n
    integer :: v
    v = make_value(code, type, x, y, n)
    call link_last(here, v)
  end function add_value

  function comparison_for(code) result(comparison)   ! that chooses the first operand of smaller and larger
    integer, intent(in) :: code
    integer :: comparison
    comparison = o_less
    if (code == o_larger) comparison = o_greater
  end function comparison_for

  function fitted(v, type) result(w)                 ! an operand with the width of the operation. Integers can have another one
    integer, intent(in) :: v, type
    integer :: w
    w = v
    if (v == 0) then
      is_correct = .false.
    else if (class_of(type_of(v)) /= class_of(type)) then
      if (type_of(v) == t_none .or. type_is_real(type_of(v)) .or. type_is_real(type)) then
        is_correct = .false.
        return
      end if
      w = add_value(o_convert, type, v, 0, 0_int64)
      a_of(w) = type_of(v)
    end if
  end function fitted

  ! correct: .false. if the procedure contains something that the optimiser does not know
  subroutine read_procedure(list, first, last, save_name, correct)
    type(code_list), intent(in) :: list
    integer, intent(in) :: first, last, save_name    ! save_name: of the procedure that works as setjmp
    logical, intent(out) :: correct
    integer :: i, highest, code
    call need_value_room(2*(last - first) + 100)
    values_count = 0
    operands = 0
    block_count = 0
    order_count = 0
    case_total = 0
    variables = 0
    has_waiting = .false.
    known_count = 0
    returns_twice = .false.
    has_sparing = .false.
    changes = 0
    wide_name = 0
    wide_used = .false.
    rare_used = .false.
    has_late_calls = .false.
    is_expanding = .false.
    level = 0
    scope_at(1) = s_own
    nest_at(1) = 0
    object_nest = -1
    facts = 0
    scopes = s_own
    scope = s_own
    given_count = 0
    local_base = 0
    frame_bytes = list%op(first)%n
    own_bytes = frame_bytes
    depth = 0
    nested = 0
    is_correct = .true.
    highest = 0
    do i = first, last
      code = list%op(i)%code
      if (code == o_label .or. code == o_jump .or. code == o_case) highest = max(highest, list%op(i)%a)
      if (code == o_call .and. list%op(i)%a == save_name) returns_twice = .true.
    end do
    call grow(label_block, highest + 1)
    do i = 1, highest
      label_block(i) = 0
    end do
    labels = highest
    label_shift = 0
    call start_block(new_block())
    call grow(scope_start, 16)
    scope_start(s_all) = here
    scope_start(s_own) = here
    i = first + 1
    do while (i < last)
      call read_operation(list, i)
      if (.not. is_correct) exit
      i = i + 1
    end do
    if (end_kind(here) == e_none) call end_block(e_return, 0, 0, 0)
    correct = is_correct .and. nested == 0
    if (has_waiting) call settle_facts()
  end subroutine read_procedure

  recursive subroutine read_operation(list, i)
    type(code_list), intent(in) :: list
    integer, intent(inout) :: i                      ! behind a test or cases that are read with it: the last of them
    integer :: code, type, v, x, y, z, count, fact, second
    integer(int64) :: n
    code = list%op(i)%code
    type = list%op(i)%type
    n = list%op(i)%n
    select case (code)
    case (o_variable, o_shared)
      call add_variable(local_base + n, int(list%op(i)%a, int64))
      variable_is_shared(variables) = code == o_shared
    case (o_constant)
      call push(add_value(code, type, 0, 0, n))
    case (o_address, o_procedure_address)
      v = add_value(code, t_u64, 0, 0, n)
      a_of(v) = list%op(i)%a
      call push(v)
    case (o_local)
      v = add_value(code, t_u64, 0, 0, local_base + n)
      a_of(v) = variable_at(local_base + n)
      call push(v)
      if (list%op(i - 1)%code == o_fence) x = add_value(o_fence, t_none, v, 0, 0_int64)      ! volatile: it stays in memory
    case (o_parameter)
      if (level > 0) then                            ! with the load behind it
        i = i + 1
        call push_address(as_type((given_value(given + int(n))), list%op(i)%type), (given_fact(given + int(n))))
        return
      end if
      v = add_value(code, t_u64, 0, 0, 0_int64)
      a_of(v) = int(n)
      call push(v)
    case (o_load)
      x = pop_place()
      fact = popped
      x = fitted(x, t_u64)
      v = add_value(code, type, x, 0, 0_int64)
      fact_of(v) = fact
      second = fact_in(kept_in(x, type))
      if (second == 0 .and. type == t_u64) call find_data(fact, x, v, second)
      call push_address(v, second)
    case (o_store, o_assign)
      y = pop()
      second = popped
      x = pop_place()
      fact = popped
      x = fitted(x, t_u64)
      y = fitted(y, type)
      call keep_fact(x, type, second)
      call note_box_use(y)
      v = add_value(o_store, type, x, y, 0_int64)
      fact_of(v) = fact
      if (code == o_assign) call push(y)
    case (o_duplicate)
      v = pop_place()
      fact = popped
      call push_address(v, fact)
      call push_address(v, fact)
    case (o_discard)
      v = pop()
    case (o_negate, o_square_root, o_leading_zeros)
      x = pop()
      x = fitted(x, type)
      call push(add_value(code, type, x, 0, 0_int64))
    case (o_convert)
      x = pop()
      fact = popped
      if (type_bytes(type) < 8 .or. type_is_real(type)) fact = 0
      x = fitted(x, list%op(i)%a)
      v = add_value(code, type, x, 0, 0_int64)
      a_of(v) = list%op(i)%a
      call push_address(v, fact)
    case (o_call, o_call_address)
      z = 0
      if (code == o_call_address) z = pop()
      count = int(n)
      if (depth < count) then
        is_correct = .false.
        return
      end if
      if (code == o_call_address .and. knows_procedures .and. list%op(i - 1)%code == o_candidate) then
        call choose_call(list, i, z)
      else
        call read_call(list, i, code, z)
      end if
    case (o_object)
      call note_object(n, int(list%op(i)%a))
    case (o_nest)
      if (list%op(i + 1)%code == o_object) then
        object_nest = int(n)
      else
        nest_at(level + 1) = int(n)
      end if
    case (o_elsewhere, o_any_order, o_candidate, o_one_rounding, o_spares, o_changes)
    case (o_rounded)
      if (code_of(stack(depth)) == o_multiply .and. n_of(stack(depth)) == 0) n_of(stack(depth)) = is_rounded
    case (o_waits)
      if (code_of(stack(depth)) == o_multiply .and. n_of(stack(depth)) == 0) then
        n_of(stack(depth)) = is_rounded
        a_of(stack(depth)) = is_waiting
      end if
    case (o_distant)
      if (code_of(stack(depth)) == o_load) is_distant(stack(depth)) = 1
    case (o_pure)
      call note_pure(list, i)
    case (o_vectors)
      if (level == 0) wide_name = list%op(i)%a       ! it asks for AVX2
    case (o_fence)
      v = add_value(code, t_none, 0, 0, 0_int64)
    case (o_mark, o_take, o_release)
      count = 1
      if (code == o_mark) count = 0
      y = 0
      if (count == 1) y = fitted(pop(), t_i64)
      x = new_operands(count)
      if (count == 1) operand(x) = y
      type = t_i64
      if (code == o_release) type = t_none
      v = add_value(o_call, type, x, count, m_take)
      if (code == o_mark) n_of(v) = m_mark
      if (code == o_mark .and. n == 1) n_of(v) = m_complete_mark
      if (code == o_release) n_of(v) = m_release
      if (knows_procedures) then
        if (procedure_at(list%op(i)%a) > 0) has_late_calls = .true.
      end if
      a_of(v) = list%op(i)%a
      if (code /= o_release) call push(v)
    case (o_copy_memory)
      z = fitted(pop(), t_i64)
      y = pop()
      second = popped
      x = pop()
      fact = popped
      v = add_value(code, t_none, x, y, 0_int64)
      z_of(v) = z
      fact_of(v) = fact
      a_of(v) = second
      call note_box_use(x)
    case (o_clear_memory)
      y = fitted(pop(), t_i64)
      x = pop()
      fact = popped
      call note_box_use(x)
      v = add_value(code, t_none, x, y, 0_int64)
      fact_of(v) = fact
    case default
      if (code >= o_add .and. code <= o_shift_right .or. code == o_multiply_high .or. code == o_smaller .or. code == o_larger) then
        y = pop()
        second = popped
        x = pop()
        fact = 0
        if (code == o_add) fact = better_fact(popped, second)  ! only one of them is an address
        x = fitted(x, type)
        y = fitted(y, type)
        call note_box_use(x)
        call note_box_use(y)
        n = 0
        if (list%op(i - 1)%code == o_any_order .and. type_is_real(type)) then
          if (code == o_add .or. code == o_subtract .or. code == o_smaller .or. code == o_larger) n = 1
        end if
        if (list%op(i - 1)%code == o_one_rounding .and. code_of(y) == o_multiply) then
          n = is_fused                               ! see fused.f90
          n_of(y) = is_fused
        end if
        if ((code == o_smaller .or. code == o_larger) .and. .not. type_is_real(type)) then
          z = add_value(comparison_for(code), t_i32, x, y, 0_int64)
          a_of(z) = type
          v = add_value(c_select, type, x, y, 0_int64)
          z_of(v) = z
          call push(v)
        else
          call push_address(add_value(code, type, x, y, n), fact)
        end if
      else if (code >= o_equal .and. code <= o_greater_equal) then
        y = pop()                                    ! a_of: the type of the operands
        x = pop()
        x = fitted(x, type)
        y = fitted(y, type)
        v = add_value(code, t_i32, x, y, 0_int64)
        a_of(v) = type
        call push(v)
      else
        call read_control(list, i)
      end if
    end select
  end subroutine read_operation

  recursive subroutine read_call(list, i, code, address)               ! of the procedure that operation i names, or of an address
    type(code_list), intent(in) :: list
    integer, intent(in) :: i, code, address
    integer :: k, v, x, count
    if (code == o_call) then
      x = wide_form(list%op(i)%a, f_rare)
      if (x > 0) then
        call read_rare(list, i, x)
        return
      end if
      if (is_inlined(list, (list%op(i)%a), int(list%op(i)%n))) then
        if (is_expanding .or. list%op(i - 1)%code /= o_pure .or. wide_form(list%op(i)%a, f_always) == 0) then
          call read_inside(list, (list%op(i)%a), (list%op(i)%type), int(list%op(i)%n))
          return
        end if
        has_late_calls = .true.
      end if
    end if
    count = int(list%op(i)%n)
    x = new_operands(count)
    do k = 1, count
      operand(x + k - 1) = stack(depth - count + k)
      call note_other_use((stack(depth - count + k)))
    end do
    depth = depth - count
    v = add_value(code, list%op(i)%type, x, count, 0_int64)
    z_of(v) = address
    a_of(v) = list%op(i)%a
    if (is_expanding) n_of(v) = -expanded            ! the longer way of taking or releasing. Others get the address of a variable
    do k = x, x + count - 1
      if (code_of(operand(k)) == o_local .and. is_expanding) n_of(v) = 0
    end do
    if (list%op(i - 1)%code == o_pure) n_of(v) = m_pure
    call read_sparing(list, i, v)
    if (list%op(i)%type /= t_none) call push(v)
  end subroutine read_call

  ! What the lines in front of call v say: scale_of is -1 if it keeps no address, -2 if it also changes no descriptor, and below
  ! that -3 - k if only the objects changed(k + 1), ... change, and there are changed(k) of them
  subroutine read_sparing(list, i, v)
    type(code_list), intent(in) :: list
    integer, intent(in) :: i, v
    integer :: k, m, count, fact, outside
    k = i - 1
    do while (list%op(k)%code == o_candidate)
      k = k - 1
    end do
    count = 0
    do while (list%op(k)%code == o_changes)
      k = k - 1
      count = count + 1
    end do
    if (list%op(k)%code /= o_spares) return
    has_sparing = .true.
    scale_of(v) = -1 - int(list%op(k)%n)
    if (list%op(k)%n < 2) return
    call grow(changed, changes + count + 1)
    scale_of(v) = -4 - changes
    changed(changes + 1) = count
    do m = 1, count
      outside = 0
      if (list%op(k + m)%n < 0) call add_fact(s_all, int(-list%op(k + m)%n), 0, 0, outside)
      call add_fact(scope, int(abs(list%op(k + m)%n)), outside, 0, fact)
      changed(changes + 1 + m) = fact
    end do
    changes = changes + count + 1
  end subroutine read_sparing

  subroutine read_rare(list, i, name)                ! name: the function for the rare case. The first argument is on top
    type(code_list), intent(in) :: list
    integer, intent(in) :: i, name
    integer :: k, v
    do k = 0, 2
      call note_other_use((stack(depth - k)))
    end do
    rare_used = .true.
    v = add_value(c_rare, list%op(i)%type, stack(depth), stack(depth - 2), 0_int64)
    z_of(v) = stack(depth - 1)
    a_of(v) = name
    depth = depth - 3
    call push(v)
  end subroutine read_rare

  ! The program knows procedures that this address can have: each gets a comparison and a call of its own, which can then become its
  ! operations
  recursive subroutine choose_call(list, i, address)
    type(code_list), intent(in) :: list
    integer, intent(in) :: i, address
    integer :: k, count, type, v, behind, direct, next, own, kept(most_kept), kept_facts(most_kept)
    integer(int64) :: place
    count = int(list%op(i)%n)
    if (count > most_kept) then
      call read_call(list, i, o_call_address, address)
      return
    end if
    do k = 1, count
      kept(k) = stack(depth - count + k)
      kept_facts(k) = stack_fact(depth - count + k)
    end do
    depth = depth - count
    type = list%op(i)%type
    place = iand(frame_bytes + 7, -8_int64)
    frame_bytes = place + 8
    call add_variable(place, 8_int64)
    own = variables
    behind = new_block()
    k = i - 1
    do while (list%op(k)%code == o_candidate)
      v = add_value(o_procedure_address, t_u64, 0, 0, 0_int64)
      a_of(v) = list%op(k)%a
      v = add_value(o_equal, t_i32, address, v, 0_int64)
      a_of(v) = t_u64
      direct = new_block()
      next = new_block()
      call end_block(e_branch, v, direct, next)
      call start_block(direct)
      call call_kept(list, k, o_call, 0, count, kept, kept_facts, own, behind)
      call start_block(next)
      k = k - 1
    end do
    call call_kept(list, i, o_call_address, address, count, kept, kept_facts, own, behind)
    call start_block(behind)
    if (type == t_none) return
    v = add_value(o_local, t_u64, 0, 0, place)
    a_of(v) = own
    call push(add_value(o_load, type, v, 0, 0_int64))

  end subroutine choose_call

  recursive subroutine call_kept(list, i, code, address, count, kept, kept_facts, own, behind)
    type(code_list), intent(in) :: list
    integer, intent(in) :: i, code, address, count, kept(:), kept_facts(:), own, behind
    integer :: k, v, x
    do k = 1, count
      call push_address((kept(k)), (kept_facts(k)))
    end do
    call read_call(list, i, code, address)
    if (list%op(i)%type /= t_none) then
      v = pop()
      x = add_value(o_local, t_u64, 0, 0, variable_offset(own))
      a_of(x) = own
      x = add_value(o_store, list%op(i)%type, x, v, 0_int64)
    end if
    call end_block(e_jump, 0, behind, 0)
  end subroutine call_kept

  subroutine note_pure(list, i)                      ! the function of the call behind it, and the forms with registers
    type(code_list), intent(in) :: list
    integer, intent(in) :: i
    integer :: k
    if (list%op(i)%n == 0 .or. list%op(i)%n == f_itself) return
    k = i + 1
    do while (list%op(k)%code == o_pure)
      k = k + 1
    end do
    if (wide_form(list%op(k)%a, int(list%op(i)%n)) > 0 .or. pure_count == size(pure_name)) return
    pure_count = pure_count + 1
    pure_name(pure_count) = list%op(k)%a
    pure_wide(pure_count) = list%op(i)%a
    pure_lanes(pure_count) = int(list%op(i)%n)
  end subroutine note_pure

  function wide_form(name, lanes) result(wide)       ! of a function, 0: none for so many lanes
    integer, intent(in) :: name, lanes
    integer :: wide, k
    wide = 0
    do k = 1, pure_count
      if (pure_name(k) == name .and. pure_lanes(k) == lanes) wide = pure_wide(k)
    end do
  end function wide_form

  ! The address on the stack belongs to this object of the present procedure. k < 0: a part with memory of its own, which is another
  ! object than all other such parts in every procedure. k = 1 adds that a descriptor stands there
  subroutine note_object(k, bytes)
    integer(int64), intent(in) :: k
    integer, intent(in) :: bytes
    integer :: fact, outside, i, nest
    nest = object_nest
    object_nest = -1
    if (depth == 0) return
    outside = stack_fact(depth)
    if (k == 1) then
      call add_fact(s_all, 1, outside, 0, fact)
      stack_fact(depth) = fact
      return
    end if
    do while (outside > 0)
      if (fact_scope(outside) /= scope .and. fact_scope(outside) /= s_all) exit
      outside = fact_outside(outside)
    end do
    if (k < 0) then
      call add_fact(s_all, int(-k), outside, 0, fact)
      outside = fact
    end if
    i = level
    do while (nest >= 0 .and. i > 0)                 ! all procedures up to the one of the variable know it by this number
      if (nest_at(i + 1) <= nest) exit
      i = i - 1
    end do
    do while (i <= level)
      call add_fact(scope_at(i + 1), int(abs(k)), outside, bytes, fact)
      outside = fact
      i = i + 1
    end do
    stack_fact(depth) = fact
  end subroutine note_object

  subroutine add_fact(in_scope, object, outside, bytes, fact)
    integer, intent(in) :: in_scope, object, outside, bytes
    integer, intent(out) :: fact
    facts = facts + 1
    fact = facts
    call grow(fact_scope, facts)
    call grow(fact_object, facts)
    call grow(fact_outside, facts)
    call grow(fact_base, facts)
    call grow(fact_bytes, facts)
    if (.not. allocated(fact_waited)) allocate (fact_waited(1000))
    if (size(fact_waited) < facts) call grow_logical(fact_waited)
    fact_waited(fact) = .false.
    fact_scope(fact) = in_scope
    fact_object(fact) = object
    fact_outside(fact) = outside
    fact_base(fact) = 0                              ! what waits gets it later
    if (depth > 0) fact_base(fact) = stack(depth)
    fact_bytes(fact) = bytes
  end subroutine add_fact

  function kept_in(x, type) result(k)                ! the variable that begins with the address at place x, otherwise 0
    integer, intent(in) :: x, type
    integer :: k
    k = 0
    if (code_of(x) /= o_local .or. type /= t_u64) return
    k = a_of(x)
    if (k == 0) return
    if (variable_offset(k) /= n_of(x) .or. variable_bytes(k) < 8) k = 0
  end function kept_in

  function fact_in(k) result(fact)
    integer, intent(in) :: k
    integer :: fact
    fact = 0
    if (k == 0) return
    if (kept_fact(k) == -1) return
    if (waiting_fact(k) == 0) then
      call add_fact(s_waiting, k, 0, 0, fact)
      waiting_fact(k) = fact
      fact_waited(fact) = .true.
      has_waiting = .true.
    end if
    fact = waiting_fact(k)
  end function fact_in

  ! A descriptor of kind 3 begins with the address of its object, which has the same number with kind 0
  recursive subroutine find_data(fact, x, v, data)   ! fact: of the address x, where the load v found an address
    integer, intent(in) :: fact, x, v
    integer, intent(out) :: data
    integer :: outside
    data = 0
    if (fact == 0) return
    call find_data((fact_outside(fact)), x, v, data)
    if (fact_object(fact) <= 3 .or. iand(fact_object(fact), 3) /= 3 .or. fact_base(fact) /= x) return
    outside = data
    call add_fact((fact_scope(fact)), fact_object(fact) - 3, outside, 0, data)
    fact_base(data) = v
  end subroutine find_data

  subroutine keep_fact(x, type, fact)                ! fact: of the address that is stored at x
    integer, intent(in) :: x, type, fact
    integer :: k
    if (code_of(x) /= o_local) return
    k = a_of(x)
    if (k == 0) return
    if (n_of(x) >= variable_offset(k) + 8) return    ! the rest of a box
    if (kept_in(x, type) == 0 .or. fact == 0) then
      kept_fact(k) = -1
    else if (fact == waiting_fact(k)) then           ! the variable moves within the same object
      return
    else if (kept_fact(k) == 0) then
      kept_fact(k) = fact
    else if (kept_fact(k) > 0) then
      if (.not. are_same_facts((kept_fact(k)), fact)) kept_fact(k) = -1
    end if
  end subroutine keep_fact

  function are_same_facts(f, g) result(answer)
    integer, intent(in) :: f, g
    logical :: answer
    answer = fact_scope(f) == fact_scope(g) .and. fact_object(f) == fact_object(g) .and. fact_outside(f) == fact_outside(g)
  end function are_same_facts

  subroutine note_other_use(v)                       ! of an address, so that others can store there
    integer, intent(in) :: v
    if (v == 0) return
    if (code_of(v) /= o_local) return
    if (a_of(v) > 0) kept_fact(a_of(v)) = -1
  end subroutine note_other_use

  subroutine note_box_use(v)                         ! the same for a variable that is more than one address
    integer, intent(in) :: v
    if (v == 0) return
    if (code_of(v) /= o_local) return
    if (a_of(v) == 0) return
    if (variable_bytes(a_of(v)) /= 8) call note_other_use(v)
  end subroutine note_box_use

  function whole_type(bytes) result(type)            ! of a number with so many bytes, if there is one
    integer(int64), intent(in) :: bytes
    integer :: type
    type = t_none
    if (bytes == 1) type = t_u8
    if (bytes == 2) type = t_u16
    if (bytes == 4) type = t_u32
    if (bytes == 8) type = t_u64
  end function whole_type

  function better_fact(f, g) result(fact)
    integer, intent(in) :: f, g
    integer :: fact
    fact = max(f, g)
    if (f == 0 .or. g == 0) return
    if (fact_scope(fact) == s_waiting) fact = min(f, g)
  end function better_fact

  subroutine settle_facts()
    integer :: f, k, round, source, in_scope
    logical :: is_changed
    do round = 1, 10                                 ! what is stored can wait for another variable
      is_changed = .false.
      do f = 1, facts
        if (fact_scope(f) /= s_waiting) cycle
        k = fact_object(f)
        source = kept_fact(k)
        if (variable_is_shared(k)) source = -1
        if (source > 0) then
          if (fact_scope(source) == s_waiting) cycle
          fact_base(f) = fact_base(source)
          fact_bytes(f) = fact_bytes(source)
          fact_outside(f) = fact_outside(source)
          fact_object(f) = fact_object(source)
          fact_scope(f) = fact_scope(source)
        else
          fact_scope(f) = s_nothing
          fact_object(f) = 0
        end if
        is_changed = .true.
      end do
      if (.not. is_changed) exit
    end do
    do f = 1, facts
      if (fact_scope(f) == s_waiting) then
        fact_scope(f) = s_nothing
        fact_object(f) = 0
      end if
    end do
    do f = 1, facts                                  ! only the last thing said in a scope counts, as in note_object
      k = fact_outside(f)
      if (k == 0) cycle
      if (.not. fact_waited(k) .or. fact_object(f) == 1) cycle
      in_scope = fact_scope(f)
      if (in_scope == s_all) in_scope = fact_scope(f + 1)
      do while (k > 0)
        if (fact_scope(k) /= in_scope .and. fact_scope(k) /= s_all .and. fact_scope(k) /= s_nothing) exit
        k = fact_outside(k)
      end do
      fact_outside(f) = k
    end do
  end subroutine settle_facts

  subroutine grow_logical(list)
    logical, allocatable, intent(inout) :: list(:)
    logical, allocatable :: larger(:)
    integer :: i
    allocate (larger(2*size(list)))
    do i = 1, size(list)
      larger(i) = list(i)
    end do
    call move_alloc(larger, list)
  end subroutine grow_logical

  function final_block(b) result(c)                  ! where the values of the block stand now
    integer, intent(in) :: b
    integer :: c
    c = b
    do while (joined_to(c) > 0)
      c = joined_to(c)
    end do
  end function final_block

  recursive subroutine read_control(list, i)
    type(code_list), intent(in) :: list
    integer, intent(inout) :: i
    integer :: code, b, c, v, k, x
    code = list%op(i)%code
    select case (code)
    case (o_return)
      v = 0
      if (list%op(i)%type /= t_none) v = pop()
      if (level > 0) then
        if (v > 0) then
          x = add_value(o_local, t_u64, 0, 0, result_place)
          a_of(x) = variable_at(result_place)
          v = fitted(v, list%op(i)%type)
          x = add_value(o_store, list%op(i)%type, x, v, 0_int64)
        end if
        call end_block(e_jump, 0, nest_end(return_nest), 0)
        call start_block(new_block())
        return
      end if
      call end_block(e_return, v, 0, 0)
      end_type(here) = list%op(i)%type
      call start_block(new_block())
    case (o_block, o_loop, o_if)
      call open_nest(list, i)
    case (o_else)
      call close_arm()
      call start_block(nest_start(nested))
      nest_code(nested) = o_else
    case (o_end)
      call close_nest()
    case (o_branch, o_branch_if)
      k = nested - int(list%op(i)%n)
      if (k < 1) then
        is_correct = .false.
        return
      end if
      if (code == o_branch) then
        call jump_to_nest(list, k)
        call start_block(new_block())
      else
        v = pop()
        c = new_block()
        if (nest_code(k) == o_loop) then
          b = new_block()
          call end_block(e_branch, v, b, c)
          call start_block(b)
          call jump_to_nest(list, k)
        else
          call end_block(e_branch, v, nest_end(k), c)
        end if
        call start_block(c)
      end if
    case (o_label)
      b = block_of_label(list%op(i)%a)
      call end_block(e_jump, 0, b, 0)
      call start_block(b)
    case (o_jump)
      call end_block(e_jump, 0, block_of_label(list%op(i)%a), 0)
      call start_block(new_block())
    case (o_switch)
      v = pop()
      b = here
      c = new_block()
      call end_block(e_switch, v, c, 0)
      case_first(b) = case_total + 1
      case_count(b) = int(list%op(i)%n)
      do k = 1, case_count(b)
        case_total = case_total + 1
        call grow_long(case_number, case_total)
        call grow(case_to, case_total)
        case_number(case_total) = list%op(i + k)%n
        case_to(case_total) = block_of_label(list%op(i + k)%a)
      end do
      i = i + case_count(b)
      call start_block(c)
    case default
      is_correct = .false.
    end select
  end subroutine read_control

  ! ------ Procedures in place of their calls

  subroutine open_inlining(list, names)              ! names: how many there are
    type(code_list), intent(in) :: list
    integer, intent(in) :: names
    integer :: i
    call grow(procedure_at, names + 1)
    call grow(calls_of, names + 1)
    do i = 1, names
      procedure_at(i) = 0
      calls_of(i) = 0
    end do
    do i = 1, list%count
      if (list%op(i)%code == o_procedure) procedure_at(list%op(i)%a) = i
      if (list%op(i)%code == o_call .or. list%op(i)%code == o_candidate) calls_of(list%op(i)%a) = calls_of(list%op(i)%a) + 1
      if (list%op(i)%code == o_pure) call note_pure(list, i)
    end do
    readings = readings + 1
    knows_procedures = .true.
  end subroutine open_inlining

  subroutine close_inlining()
    knows_procedures = .false.
  end subroutine close_inlining

  function is_counted(code) result(answer)           ! the others become no instruction, or a part of one
    integer, intent(in) :: code
    logical :: answer
    answer = code /= o_object .and. code /= o_nest .and. code /= o_spares .and. code /= o_changes .and. code /= o_vectors .and. &
             code /= o_elsewhere .and. &
             code /= o_variable .and. code /= o_shared .and. code /= o_constant .and. code /= o_local .and. &
             code /= o_parameter .and. code /= o_block .and. code /= o_loop .and. code /= o_end .and. code /= o_convert
  end function is_counted

  subroutine open_fitness()
    integer :: i
    call grow(fitness, size(procedure_at))
    do i = 1, size(fitness)
      fitness(i) = f_unknown
    end do
    judged_reading = readings
  end subroutine open_fitness

  function length_of(list, name) result(length)      ! of a procedure that is there and fit
    type(code_list), intent(in) :: list
    integer, intent(in) :: name
    integer :: length, i
    if (judged_reading /= readings) call open_fitness()
    if (fitness(name) == f_unknown) call judge(list, name)
    length = 1000000
    if (fitness(name) >= f_good) then
      length = 0
      i = procedure_at(name) + 1
      do while (list%op(i)%code /= o_end_procedure)
        if (is_counted((list%op(i)%code))) length = length + 1
        if (length > longest_of(name)) return
        i = i + 1
      end do
    end if
  end function length_of

  function longest_of(name) result(length)           ! in a loop, a longer procedure can stand in place of its only call
    integer, intent(in) :: name
    integer :: length
    length = loop_length
    if (calls_of(name) == 1 .or. wide_form(name, f_always) > 0) length = single_length
  end function longest_of

  subroutine judge(list, name)
    type(code_list), intent(in) :: list
    integer, intent(in) :: name
    integer :: i, code, length
    logical :: is_straight
    is_straight = .true.
    fitness(name) = f_bad
    i = procedure_at(name)
    if (i == 0) return
    length = 0
    if (list%op(i)%n > largest_frame) return
    i = i + 1
    do while (list%op(i)%code /= o_end_procedure)
      code = list%op(i)%code
      if (code == o_call .and. list%op(i)%a == name) return
      if (code == o_local .and. list%op(i)%n < 8) return       ! the address of the whole local memory
      if (code == o_parameter .and. list%op(i + 1)%code /= o_load) return
      if (code == o_if .or. code == o_loop .or. code == o_switch .or. code == o_call .or. code == o_call_address .or. &
          code == o_branch .or. code == o_branch_if .or. code == o_label) is_straight = .false.
      if (is_counted(code)) length = length + 1
      if (length > longest_of(name)) return
      i = i + 1
    end do
    fitness(name) = f_good
    if (is_straight) fitness(name) = f_straight
  end subroutine judge

  function is_inlined(list, name, count) result(answer)        ! the operands are on the stack
    type(code_list), intent(in) :: list
    integer, intent(in) :: name, count
    logical :: answer
    integer :: k, length, short, first, from, to
    answer = .false.
    if (.not. knows_procedures .or. level == deepest .or. returns_twice) return
    if (values_count > most_values .and. wide_form(name, f_always) == 0) return
    do k = 1, level
      if (inside(k) == name) return
    end do
    length = length_of(list, name)
    if (length > longest_of(name)) return
    if (length > loop_length .and. wide_form(name, f_always) == 0) then
      do k = 1, level                                ! its only call is in a procedure that can have several copies
        if (calls_of(inside(k)) /= 1) return
      end do
    end if
    short = always_length
    if (fitness(name) == f_straight) short = straight_length
    if (expanded > 0) then                           ! a longer way within stays a call
      if (level > 0 .and. length > short) return
    else if (length > short .and. wide_form(name, f_always) == 0) then
      do k = 1, nested
        if (nest_code(k) == o_loop) answer = .true.
      end do
      if (calls_of(name) == 1) answer = .true.
      if (length <= local_length) then               ! variables whose address it gets can move to registers
        do k = 0, count - 1
          if (code_of(stack(depth - k)) == o_local) answer = .true.
        end do
      end if
      if (.not. answer) return
      answer = .false.
    end if
    first = procedure_at(name)
    k = first
    do while (list%op(k)%code /= o_end_procedure)    ! the parameters have to be what the procedure loads
      k = k + 1
      if (list%op(k)%code /= o_parameter) cycle
      if (list%op(k)%n < 0 .or. list%op(k)%n >= count) return
      from = type_of(stack(depth - int(list%op(k)%n)))
      to = list%op(k + 1)%type
      if (from == to) cycle
      if (type_is_real(from) .or. type_is_real(to)) return
    end do
    answer = .true.
  end function is_inlined

  function as_type(v, type) result(w)                ! an integer as a load from the memory of a parameter gives it
    integer, intent(in) :: v, type
    integer :: w
    w = v
    if (type_of(v) == type) return
    w = add_value(o_convert, type, v, 0, 0_int64)
    a_of(w) = type_of(v)
  end function as_type

  recursive subroutine read_inside(list, name, type, count)
    type(code_list), intent(in) :: list
    integer, intent(in) :: name, type, count
    integer :: i, k, x, old_given, old_nest, old_depth, old_scope, old_shift
    integer(int64) :: old_base, old_result, bytes
    old_given = given
    old_nest = return_nest
    old_base = local_base
    old_result = result_place
    given = given_count + 1
    given_count = given_count + count
    call grow(given_value, given_count + 1)
    call grow(given_fact, given_count + 1)
    do k = 0, count - 1                              ! the first parameter is the last value
      given_value(given + k) = stack(depth - k)
      given_fact(given + k) = stack_fact(depth - k)
    end do
    depth = depth - count
    old_depth = depth
    level = level + 1
    inside(level) = name
    old_scope = scope
    scopes = scopes + 1
    scope = scopes
    scope_at(level + 1) = scope
    nest_at(level + 1) = 0
    call grow(scope_start, scopes)
    scope_start(scope) = here
    result_place = iand(frame_bytes + 7, -8_int64)
    local_base = result_place + 8
    bytes = list%op(procedure_at(name))%n
    frame_bytes = local_base + bytes
    call add_variable(result_place, 8_int64)
    call open_nest_room()
    return_nest = nested
    nest_code(nested) = o_block
    nest_end(nested) = new_block()
    old_shift = label_shift
    i = procedure_at(name) + 1
    call shift_labels(list, i)
    do while (list%op(i)%code /= o_end_procedure)
      call read_operation(list, i)
      if (.not. is_correct) return
      i = i + 1
    end do
    if (nested /= return_nest) is_correct = .false.
    call end_block(e_jump, 0, nest_end(nested), 0)
    call start_block(nest_end(nested))
    nested = nested - 1
    depth = old_depth
    if (type /= t_none) then
      x = add_value(o_local, t_u64, 0, 0, result_place)
      a_of(x) = variable_at(result_place)
      call push(add_value(o_load, type, x, 0, 0_int64))
    end if
    level = level - 1
    scope = old_scope
    label_shift = old_shift
    given_count = given - 1
    given = old_given
    return_nest = old_nest
    local_base = old_base
    result_place = old_result
  end subroutine read_inside

  ! The operations of the functions that read_call has left as calls. Until now equal calls could become one, and move out of loops.
  ! Also those that take and release memory for the values of a statement: while they are calls, temporaries.f90 knows them
  subroutine expand_calls(list)
    type(code_list), intent(in) :: list
    integer :: v, k, last, name, count, place, old_order
    has_late_calls = .false.
    is_expanding = .true.
    last = values_count
    do v = 1, last
      if (block_of(v) == 0 .or. code_of(v) /= o_call) cycle
      if (n_of(v) <= 0) cycle
      name = a_of(v)
      if (n_of(v) == m_pure .and. wide_form(name, f_always) == 0) cycle
      expanded = n_of(v)
      if (n_of(v) == m_pure) expanded = 0
      count = y_of(v)
      depth = 0
      do k = 1, count
        call push(final_value(operand(x_of(v) + k - 1)))
      end do
      if (.not. is_inlined(list, name, count)) then
        if (n_of(v) /= m_pure) n_of(v) = -n_of(v)
        cycle
      end if
      place = order_count
      do while (place > 0)
        if (order(place) == block_of(v)) exit
        place = place - 1
      end do
      if (place == 0) cycle                          ! nothing leads there any more
      old_order = order_count
      call open_at(v)
      call read_inside(list, name, (type_of(v)), count)
      if (type_of(v) /= t_none) then
        k = pop()
        call pass_uses(v, k)
      end if
      call close_at(v, place, old_order)
    end do
    is_expanding = .false.
    expanded = 0
    if (has_waiting) call settle_facts()
  end subroutine expand_calls

  subroutine take_end(b, from)                       ! b ends as from did
    integer, intent(in) :: b, from
    end_kind(b) = end_kind(from)
    end_value(b) = end_value(from)
    end_type(b) = end_type(from)
    to_1(b) = to_1(from)
    to_2(b) = to_2(from)
    case_first(b) = case_first(from)
    case_count(b) = case_count(from)
  end subroutine take_end

  subroutine open_at(v)                              ! what follows is read in place of v, which still knows its neighbours
    integer, intent(in) :: v
    here = block_of(v)
    last_of(here) = before_of(v)
    if (before_of(v) == 0) first_of(here) = 0
    if (before_of(v) > 0) next_of(before_of(v)) = 0
    cut_kind = end_kind(here)
    cut_value = end_value(here)
    cut_to_1 = to_1(here)
    cut_to_2 = to_2(here)
    end_kind(here) = e_none
  end subroutine open_at

  subroutine close_at(v, place, old_order)                  ! what stood behind v goes on in the present block
    integer, intent(in) :: v, place, old_order       ! place: of its block in order
    integer :: b, w, next, k, added
    b = block_of(v)
    w = next_of(v)
    do while (w > 0)
      next = next_of(w)
      call link_last(here, w)
      w = next
    end do
    block_of(v) = 0
    call end_block(cut_kind, cut_value, cut_to_1, cut_to_2)
    end_type(here) = end_type(b)
    case_first(here) = case_first(b)
    case_count(here) = case_count(b)
    if (here /= b) case_count(b) = 0                 ! the same if what was read has no jumps
    if (cut_kind == e_jump .or. cut_kind == e_branch) call come_from(b, (to_1(here)))
    if (cut_kind == e_branch .or. cut_kind == e_switch) call come_from(b, (to_2(here)))
    if (cut_kind == e_switch) then
      call come_from(b, (to_1(here)))
      do k = case_first(here), case_first(here) + case_count(here) - 1
        call come_from(b, (case_to(k)))
      end do
    end if
    added = order_count - old_order                  ! the new blocks stand behind the old one
    call grow(order, order_count + added)
    do k = order_count, old_order + 1, -1            ! the new ones wait at the end
      order(k + added) = order(k)
    end do
    do k = old_order, place + 1, -1
      order(k + added) = order(k)
    end do
    do k = 1, added
      order(place + k) = order(old_order + added + k)
    end do
  end subroutine close_at

  subroutine come_from(b, s)                         ! the phis of block s: now from the present block instead of b
    integer, intent(in) :: b, s
    integer :: v, k
    if (s == 0) return
    v = first_of(s)
    do while (v > 0)
      if (code_of(v) == c_phi) then
        do k = x_of(v), x_of(v) + y_of(v) - 1
          if (operand_from(k) == b) operand_from(k) = here
        end do
      end if
      v = next_of(v)
    end do
  end subroutine come_from

  subroutine shift_labels(list, first)               ! of the procedure whose operations begin here
    type(code_list), intent(in) :: list
    integer, intent(in) :: first
    integer :: i, code, lowest, highest
    lowest = 0
    highest = 0
    i = first
    do while (list%op(i)%code /= o_end_procedure)
      code = list%op(i)%code
      if (code == o_label .or. code == o_jump .or. code == o_case) then
        highest = max(highest, list%op(i)%a)
        if (lowest == 0) lowest = highest
        lowest = min(lowest, list%op(i)%a)
      end if
      i = i + 1
    end do
    label_shift = labels + 1 - lowest
    if (highest == 0) return
    call grow(label_block, highest + label_shift)
    do i = labels + 1, highest + label_shift
      label_block(i) = 0
    end do
    labels = highest + label_shift
  end subroutine shift_labels

  function block_of_label(label) result(b)
    integer, intent(in) :: label
    integer :: b, k
    k = label + label_shift
    if (label_block(k) == 0) then
      b = new_block()                                ! grows arrays, so not directly
      label_block(k) = b
    end if
    b = label_block(k)
  end function block_of_label

  ! A loop that begins with its test gets the test a second time at its end, where it starts again. Each round then has one jump,
  ! and what stands behind the first test is done at least once
  recursive subroutine open_nest(list, i)
    type(code_list), intent(in) :: list
    integer, intent(inout) :: i
    integer :: code, b, c, k, v
    code = list%op(i)%code
    v = 0
    if (code == o_if) v = pop()
    call open_nest_room()
    k = nested
    nest_code(k) = code
    nest_type(k) = list%op(i)%type
    b = new_block()
    nest_start(k) = b
    c = new_block()
    nest_end(k) = c
    if (code == o_if) then
      c = new_block()
      call end_block(e_branch, v, c, b)
      call start_block(c)
    else if (code == o_loop) then
      call find_test(list, k, i + 1, nest_test(k), nest_last(k))
      if (nest_test(k) == 0) then
        call end_block(e_jump, 0, b, 0)
      else
        c = i + 1
        do while (c <= nest_last(k))
          call read_operation(list, c)
          c = c + 1
        end do
        call leave_by_test(list, k, b)
        i = nest_last(k) + 1
      end if
      call start_block(b)
    end if
  end subroutine open_nest

  subroutine open_nest_room()                        ! for one more block
    integer :: k
    nested = nested + 1
    k = nested
    call grow(nest_code, k)
    call grow(nest_start, k)
    call grow(nest_end, k)
    call grow(nest_depth, k)
    call grow(nest_type, k)
    call grow(nest_test, k)
    call grow(nest_last, k)
    call grow(nest_value, k)
    nest_depth(k) = depth
    nest_type(k) = t_none
    nest_test(k) = 0
    nest_last(k) = 0
    nest_value(k) = 0
  end subroutine open_nest_room

  ! first = 0: the loop does not begin with a test. Otherwise branch_if stands behind last
  subroutine find_test(list, k, start, first, last)
    type(code_list), intent(in) :: list
    integer, intent(in) :: k, start                  ! k: place of the loop
    integer, intent(out) :: first, last
    integer :: i, code
    first = 0
    last = 0
    do i = start, min(start + longest_test, list%count)
      code = list%op(i)%code
      if (code == o_branch_if) then
        if (list%op(i)%n < 1 .or. list%op(i)%n >= k .or. i == start) return
        if (nest_code(k - int(list%op(i)%n)) == o_loop) return
        first = start
        last = i - 1
        return
      end if
      if (code /= o_load .and. code /= o_object .and. code /= o_nest .and. .not. is_pure(code)) return
    end do
  end subroutine find_test

  subroutine leave_by_test(list, k, body)            ! the condition is on the stack
    type(code_list), intent(in) :: list
    integer, intent(in) :: k, body
    integer :: v, target
    v = pop()
    target = k - int(list%op(nest_last(k) + 1)%n)
    call end_block(e_branch, v, nest_end(target), body)
  end subroutine leave_by_test

  recursive subroutine jump_to_nest(list, k)
    type(code_list), intent(in) :: list
    integer, intent(in) :: k
    integer :: i, before
    if (nest_code(k) /= o_loop) then
      call end_block(e_jump, 0, nest_end(k), 0)
    else if (nest_test(k) == 0) then
      call end_block(e_jump, 0, nest_start(k), 0)
    else
      before = depth
      i = nest_test(k)
      do while (i <= nest_last(k))
        call read_operation(list, i)
        i = i + 1
      end do
      call leave_by_test(list, k, nest_start(k))
      depth = before
    end if
  end subroutine jump_to_nest

  subroutine close_arm()                             ! of an if. A result waits for the other arm
    integer :: x, v, k
    k = nested
    if (nest_type(k) /= t_none .and. depth > nest_depth(k)) then
      v = pop()
      x = nest_value(k)
      if (x == 0) then
        x = make_value(c_phi, nest_type(k), new_operands(2), 0, 0_int64)
        nest_value(k) = x
      end if
      y_of(x) = y_of(x) + 1
      operand(x_of(x) + y_of(x) - 1) = v
      operand_from(x_of(x) + y_of(x) - 1) = here
    end if
    depth = nest_depth(k)
    call end_block(e_jump, 0, nest_end(k), 0)
  end subroutine close_arm

  subroutine close_nest()
    integer :: k, v
    k = nested
    if (nest_code(k) == o_if .or. nest_code(k) == o_else) then
      call close_arm()
      if (nest_code(k) == o_if) then
        call start_block(nest_start(k))
        call end_block(e_jump, 0, nest_end(k), 0)
      end if
    else
      call end_block(e_jump, 0, nest_end(k), 0)
    end if
    call start_block(nest_end(k))
    v = nest_value(k)
    if (v > 0) then
      call link_last(here, v)
      call push(v)
    end if
    nested = nested - 1
  end subroutine close_nest

  ! ------ Local variables

  subroutine add_variable(offset, bytes)
    integer(int64), intent(in) :: offset, bytes
    do while (known_count > 0)                       ! older ones that this memory belonged to have ended
      if (variable_offset(known(known_count)) + variable_bytes(known(known_count)) <= offset) exit
      known_count = known_count - 1
    end do
    variables = variables + 1
    call grow_long(variable_offset, variables)
    call grow_long(variable_bytes, variables)
    variable_offset(variables) = offset
    variable_bytes(variables) = bytes
    call grow(kept_fact, variables)
    call grow(waiting_fact, variables)
    kept_fact(variables) = 0
    waiting_fact(variables) = 0
    if (.not. allocated(variable_is_shared)) allocate (variable_is_shared(1000))
    if (size(variable_is_shared) < variables) call grow_logical(variable_is_shared)
    variable_is_shared(variables) = .false.
    known_count = known_count + 1
    call grow(known, known_count)
    known(known_count) = variables
  end subroutine add_variable

  function variable_at(n) result(k)                  ! 0: none
    integer(int64), intent(in) :: n
    integer :: k, low, high, middle
    k = 0
    low = 1
    high = known_count
    do while (low <= high)
      middle = (low + high)/2
      if (variable_offset(known(middle)) <= n) then
        k = known(middle)
        low = middle + 1
      else
        high = middle - 1
      end if
    end do
    if (k > 0) then
      if (n >= variable_offset(k) + max(variable_bytes(k), 1_int64)) k = 0
    end if
  end function variable_at

  ! An inner procedure gets the address of the whole local memory of its host. Read in place of its call, it gives places in this
  ! memory without their variable. 0: there is none, or several share the place
  function only_variable_at(n) result(k)
    integer(int64), intent(in) :: n
    integer :: k, i
    k = 0
    if (n < 0 .or. n >= own_bytes) return
    do i = 1, variables
      if (n < variable_offset(i) .or. n >= variable_offset(i) + variable_bytes(i)) cycle
      if (k > 0) then
        k = 0
        return
      end if
      k = i
    end do
  end function only_variable_at

  function stands_before(a, b) result(answer)        ! in the same block
    integer, intent(in) :: a, b
    logical :: answer
    integer :: v
    answer = .true.
    v = next_of(a)
    do while (v > 0)
      if (v == b) return
      v = next_of(v)
    end do
    answer = .false.
  end function stands_before

end module values
