!> A rule of the optimiser is a Fortran expression: `pattern .to. replacement .when. condition`, as in
!>
!>     (x + a) + b .to. x + (a + b) .when. calm(a) .and. calm(b)
!>
!> x, y, z stand for any value, a, b for constants, which the optimiser knows. An operation with a value is one of the program, an
!> operation with constants only is a number. The order of two operands does not matter where the operation allows both.
module rule_language
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: term, rule, node, node_list, value, number, code, type_name, as_term, operation, fact, calculate_by, of_type, between
  public :: operator(+), operator(-), operator(*), operator(/), operator(**), operator(==), operator(/=), operator(<)
  public :: operator(<=), operator(>), operator(>=), operator(.and.), operator(.or.), operator(.not.)
  public :: operator(.to.), operator(.when.)
  public :: mod, iand, ior, ieor, shiftl, shiftr
  public :: k_value, k_number, k_code, k_type, k_literal, k_operation, k_calculation, k_fact

  integer, parameter :: k_value = 1, k_number = 2, k_code = 3, k_type = 4, k_literal = 5
  integer, parameter :: k_operation = 6              ! of the program: name is that of its code
  integer, parameter :: k_calculation = 7            ! of the optimiser, with numbers
  integer, parameter :: k_fact = 8                   ! a condition: a comparison of numbers, .and., .or., .not. or a function

  type :: node
    integer :: kind = 0
    character(len=24) :: name = ''
    integer(int64) :: n = 0
    integer :: count = 0                             ! of the parts
    integer :: part(3) = 0
    integer :: of = 0                                ! type of the operands of a comparison or conversion
    integer :: type = 0                              ! of the result, 0: that of the operation around it
  end type node

  type :: term
    integer :: at = 0                                ! in node_list
  end type term

  type :: rule
    integer :: pattern = 0, replacement = 0, condition = 0
  end type rule

  type(node), allocatable :: node_list(:)

  interface operator(+)
    procedure :: add
  end interface
  interface operator(-)
    procedure :: subtract, negate
  end interface
  interface operator(*)
    procedure :: multiply
  end interface
  interface operator(/)
    procedure :: divide
  end interface
  interface operator(==)
    procedure :: equal
  end interface
  interface operator(/=)
    procedure :: not_equal
  end interface
  interface operator(<)
    procedure :: less
  end interface
  interface operator(<=)
    procedure :: less_equal
  end interface
  interface operator(>)
    procedure :: greater
  end interface
  interface operator(>=)
    procedure :: greater_equal
  end interface
  interface operator(**)
    procedure :: power
  end interface
  interface operator(.and.)
    procedure :: both
  end interface
  interface operator(.or.)
    procedure :: one_of_both
  end interface
  interface operator(.not.)
    procedure :: denied
  end interface
  interface operator(.to.)
    procedure :: to
  end interface
  interface operator(.when.)
    procedure :: when
  end interface
  interface mod
    procedure :: remainder
  end interface
  interface iand
    procedure :: and_bits
  end interface
  interface ior
    procedure :: or_bits
  end interface
  interface ieor
    procedure :: xor_bits
  end interface
  interface shiftl
    procedure :: shift_left
  end interface
  interface shiftr
    procedure :: shift_right
  end interface

contains

  function new(kind, name, part) result(t)
    integer, intent(in) :: kind
    character(len=*), intent(in) :: name
    type(term), intent(in) :: part(:)
    type(term) :: t
    type(node) :: new_node
    new_node%kind = kind
    new_node%name = name
    new_node%count = size(part)
    new_node%part(:size(part)) = part%at
    if (.not. allocated(node_list)) allocate (node_list(0))
    node_list = [node_list, new_node]
    t%at = size(node_list)
  end function new

  ! ------ What rules speak of

  function value(name) result(t)
    character(len=*), intent(in) :: name
    type(term) :: t
    t = new(k_value, name, [term ::])
  end function value

  function number(name) result(t)
    character(len=*), intent(in) :: name
    type(term) :: t
    t = new(k_number, name, [term ::])
  end function number

  function code(name) result(t)                      ! of any comparison
    character(len=*), intent(in) :: name
    type(term) :: t
    t = new(k_code, name, [term ::])
  end function code

  function type_name(name) result(t)
    character(len=*), intent(in) :: name
    type(term) :: t
    t = new(k_type, name, [term ::])
  end function type_name

  function as_term(x) result(t)                      ! whole numbers in a rule become constants
    class(*), intent(in) :: x
    type(term) :: t
    select type (x)
    type is (term)
      t = x
    type is (integer)
      t = new(k_literal, '', [term ::])
      node_list(t%at)%n = x
    class default
      error stop 'a rule has whole numbers only'
    end select
  end function as_term

  function fact(name, part) result(t)                ! a question about values and numbers, answered by a function of this name
    character(len=*), intent(in) :: name
    type(term), intent(in) :: part(:)
    type(term) :: t
    t = new(k_fact, name, part)
  end function fact

  function calculate_by(name, part) result(t)        ! a number from others
    character(len=*), intent(in) :: name
    type(term), intent(in) :: part(:)
    type(term) :: t
    t = new(k_calculation, name, part)
  end function calculate_by

  function operation(name, part) result(t)
    character(len=*), intent(in) :: name
    type(term), intent(in) :: part(:)
    type(term) :: t
    t = new(k_operation, name, part)
  end function operation

  function of_type(t, type) result(typed)            ! the result of t has this type
    type(term), intent(in) :: t, type
    type(term) :: typed
    typed = t
    node_list(t%at)%type = type%at
  end function of_type

  function between(t, type) result(typed)            ! the operands of t have this type
    type(term), intent(in) :: t, type
    type(term) :: typed
    typed = t
    node_list(t%at)%of = type%at
  end function between

  function is_known(t) result(answer)                ! to the optimiser
    type(term), intent(in) :: t
    logical :: answer
    answer = any(node_list(t%at)%kind == [k_number, k_literal, k_calculation, k_type, k_code])
  end function is_known

  function combine(x, y, name, sign) result(t)
    type(term), intent(in) :: x, y
    character(len=*), intent(in) :: name, sign
    type(term) :: t
    if (is_known(x) .and. is_known(y)) then
      t = calculate_by(sign, [x, y])
    else
      t = operation(name, [x, y])
    end if
  end function combine

  function ask(x, y, name, sign) result(t)
    type(term), intent(in) :: x, y
    character(len=*), intent(in) :: name, sign
    type(term) :: t
    if (is_known(x) .and. is_known(y)) then
      t = fact(sign, [x, y])
    else
      t = operation(name, [x, y])
    end if
  end function ask

  ! ------ Operations

  function negate(x) result(t)
    type(term), intent(in) :: x
    type(term) :: t
    if (is_known(x)) then
      t = calculate_by('-', [x])
    else
      t = operation('o_negate', [x])
    end if
  end function negate

  function add(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_add', '+')
  end function add

  function subtract(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_subtract', '-')
  end function subtract

  function multiply(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_multiply', '*')
  end function multiply

  function divide(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_divide', '/')
  end function divide

  function remainder(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_remainder', 'mod')
  end function remainder

  function and_bits(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_and', 'iand')
  end function and_bits

  function or_bits(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_or', 'ior')
  end function or_bits

  function xor_bits(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_xor', 'ieor')
  end function xor_bits

  function shift_left(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_shift_left', 'shiftl')
  end function shift_left

  function shift_right(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = combine(x, as_term(y), 'o_shift_right', 'shiftr')
  end function shift_right

  function equal(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = ask(x, as_term(y), 'o_equal', '==')
  end function equal

  function not_equal(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = ask(x, as_term(y), 'o_not_equal', '/=')
  end function not_equal

  function less(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = ask(x, as_term(y), 'o_less', '<')
  end function less

  function less_equal(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = ask(x, as_term(y), 'o_less_equal', '<=')
  end function less_equal

  function greater(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = ask(x, as_term(y), 'o_greater', '>')
  end function greater

  function greater_equal(x, y) result(t)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(term) :: t
    t = ask(x, as_term(y), 'o_greater_equal', '>=')
  end function greater_equal

  function power(n, x) result(t)                     ! 2**a
    integer, intent(in) :: n
    type(term), intent(in) :: x
    type(term) :: t
    if (n /= 2) error stop 'only powers of 2'
    t = calculate_by('2**', [x])
  end function power

  ! ------ Conditions and rules

  function both(x, y) result(t)
    type(term), intent(in) :: x, y
    type(term) :: t
    t = fact('.and.', [x, y])
  end function both

  function one_of_both(x, y) result(t)
    type(term), intent(in) :: x, y
    type(term) :: t
    t = fact('.or.', [x, y])
  end function one_of_both

  function denied(x) result(t)
    type(term), intent(in) :: x
    type(term) :: t
    t = fact('.not.', [x])
  end function denied

  function to(x, y) result(r)
    type(term), intent(in) :: x
    class(*), intent(in) :: y
    type(rule) :: r
    type(term) :: t
    t = as_term(y)
    r = rule(x%at, t%at, 0)
  end function to

  function when(r, x) result(new_rule)
    type(rule), intent(in) :: r
    type(term), intent(in) :: x
    type(rule) :: new_rule
    new_rule = rule(r%pattern, r%replacement, x%at)
  end function when

end module rule_language
