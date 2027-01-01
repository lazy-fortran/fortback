!> Writes a list of rules as a module in the subset of Fortran that builds the compiler. The rules for one operation become one
!> procedure, and tests that neighbouring rules begin with are made once for all of them
module written_rules
  use, intrinsic :: iso_fortran_env, only: int64
  use rule_language
  implicit none
  private
  public :: write_rules, matches, match_list

  type :: text
    character(len=:), allocatable :: c
  end type text

  type :: match                                      ! what a rule does, for one order of the operands
    type(text), allocatable :: tests(:), actions(:)
    character(len=24) :: root = ''                   ! the operation it is for
    integer :: rule = 0
  end type match

  type :: match_list
    type(match), allocatable :: of(:)
  end type match_list

  ! While one rule is read: where each name stands, and the conditions whose names are not all known yet
  type(match) :: now
  character(len=24), allocatable :: names(:)
  type(text), allocatable :: places(:), types(:)
  integer, allocatable :: waiting(:)
  integer :: swapped, free_nodes                     ! bits for the nodes with free order, and how many there are
  integer, allocatable :: made_from(:)               ! nodes that already have a value
  type(text), allocatable :: made_name(:)
  integer :: made

  ! While a procedure is written
  character(len=:), allocatable :: body
  character(len=24), allocatable :: loaded(:), declared(:)
  character(len=:), allocatable :: all_text

contains

  ! uses: modules, each with the names that rules can need from it
  subroutine write_rules(rules, name, comment, uses)
    type(rule), intent(in) :: rules(:)
    character(len=*), intent(in) :: name, comment, uses(:)
    type(match_list) :: list
    character(len=24), allocatable :: roots(:)
    integer :: i
    all_text = ''
    list = matches(rules)
    allocate (roots(0))
    do i = 1, size(list%of)
      if (all(roots /= list%of(i)%root)) roots = [roots, list%of(i)%root]
    end do
    call write_text([character(len=100) :: '  subroutine find_simpler(v, w)                      ! w = v: no rule fits', &
      '    integer, intent(in) :: v', '    integer, intent(out) :: w', '    w = v', '    select case (code_of(v))'])
    do i = 1, size(roots)
      if (roots(i) == 'compare') call write_text([ &
        '    case (o_equal, o_not_equal, o_less, o_less_equal, o_greater, o_greater_equal)'])
      if (roots(i) /= 'compare') call write_text(['    case ('//trim(roots(i))//')'])
      call write_text(['      call '//procedure_name(roots(i))//'(v, w)'])
    end do
    call write_text([character(len=100) :: '    end select', '  end subroutine find_simpler'])
    do i = 1, size(roots)
      call write_procedure(list, roots(i))
    end do
    print '(a)', '! '//comment//'. Written by rules/write_rules.sh, not by hand', 'module '//name, &
      '  use, intrinsic :: iso_fortran_env, only: int64'
    do i = 1, size(uses)
      call print_use(uses(i))
    end do
    print '(a)', '  implicit none', '  private', '  public :: find_simpler', '', 'contains', '', all_text, &
      'end module '//name
  end subroutine write_rules

  subroutine write_text(lines)
    character(len=*), intent(in) :: lines(:)
    integer :: i
    do i = 1, size(lines)
      all_text = all_text//trim(lines(i))//new_line('a')
    end do
  end subroutine write_text

  subroutine print_use(module_and_names)             ! only the names that the text has
    character(len=*), intent(in) :: module_and_names
    character(len=:), allocatable :: line, rest, name
    integer :: i
    i = index(module_and_names, ' ')
    line = '  use '//module_and_names(:i - 1)//', only:'
    rest = trim(module_and_names(i + 1:))//' '
    do while (rest /= '')
      i = index(rest, ' ')
      name = rest(:i - 1)
      rest = rest(i + 1:)
      if (.not. is_word_in(name, all_text)) cycle
      if (line(len(line):) /= ':') line = line//','
      if (len(line) + len(name) > 126) then
        print '(a)', line//' &'
        line = '               '
      end if
      line = line//' '//name
    end do
    print '(a)', line
  end subroutine print_use

  function is_word_in(name, c) result(answer)
    character(len=*), intent(in) :: name, c
    logical :: answer
    integer :: i, k
    character(len=*), parameter :: letters = 'abcdefghijklmnopqrstuvwxyz_0123456789'
    answer = .false.
    i = 1
    do
      k = index(c(i:), name)
      if (k == 0) return
      k = i + k - 1
      answer = index(letters, c(k - 1:k - 1)) == 0 .and. index(letters, c(k + len(name):k + len(name))) == 0
      if (answer) return
      i = k + 1
    end do
  end function is_word_in

  function procedure_name(root) result(name)
    character(len=*), intent(in) :: root
    character(len=:), allocatable :: name
    name = 'rules_for_'//trim(root(index(root, '_') + 1:))
  end function procedure_name

  ! ------ From rules to tests and actions

  function matches(rules) result(list)
    type(rule), intent(in) :: rules(:)
    type(match_list) :: list
    integer :: i, k, turn
    allocate (list%of(0))
    do i = 1, size(rules)
      turn = 0
      do
        call read_rule(rules(i), i, turn)
        do k = 1, size(list%of)
          if (is_same(list%of(k), now)) exit         ! another order that means the same
        end do
        if (k > size(list%of)) list%of = [list%of, now]
        turn = turn + 1
        if (turn >= 2**free_nodes) exit
      end do
    end do
  end function matches

  function is_same(a, b) result(answer)
    type(match), intent(in) :: a, b
    logical :: answer
    integer :: i
    answer = a%root == b%root .and. a%rule == b%rule .and. size(a%tests) == size(b%tests)
    if (.not. answer) return
    do i = 1, size(a%tests)
      if (a%tests(i)%c /= b%tests(i)%c) answer = .false.
    end do
  end function is_same

  subroutine read_rule(r, number, turn)
    type(rule), intent(in) :: r
    integer, intent(in) :: number, turn
    type(node) :: root
    character(len=:), allocatable :: w
    now = match([text ::], [text ::], '', number)
    names = [character(len=24) ::]
    places = [text ::]
    types = [text ::]
    waiting = [integer ::]
    made_from = [integer ::]
    made_name = [text ::]
    made = 0
    free_nodes = 0
    swapped = turn
    root = node_list(r%pattern)
    now%root = root%name
    if (is_compared(root%name)) now%root = 'compare'
    call bind('to', 'type', '')
    call bind('from', 'from', '')
    if (r%condition > 0) call wait_for(r%condition)
    call match_node(r%pattern, 'v', 'type')
    if (size(waiting) > 0) error stop 'a condition names something that is not in the pattern'
    w = built(r%replacement, 'type')
    if (made > 0) then                               ! the last value made is the new one
      now%actions(made)%c = 'w'//now%actions(made)%c(3:)
    else
      call act('w = '//w)
    end if
  end subroutine read_rule

  recursive subroutine wait_for(c)                   ! each part of .and. is a test of its own
    integer, intent(in) :: c
    if (node_list(c)%kind == k_fact .and. node_list(c)%name == '.and.') then
      call wait_for(node_list(c)%part(1))
      call wait_for(node_list(c)%part(2))
    else
      waiting = [waiting, c]
    end if
  end subroutine wait_for

  subroutine test(c)
    character(len=*), intent(in) :: c
    now%tests = [now%tests, text(c)]
  end subroutine test

  subroutine act(c)
    character(len=*), intent(in) :: c
    now%actions = [now%actions, text(c)]
  end subroutine act

  subroutine bind(name, place, type)
    character(len=*), intent(in) :: name, place, type
    names = [names, [character(len=24) :: name]]
    places = [places, text(place)]
    types = [types, text(type)]
  end subroutine bind

  function bound(name) result(i)
    character(len=*), intent(in) :: name
    integer :: i
    i = findloc(names, name, dim=1)
  end function bound

  subroutine test_what_is_known()                    ! the conditions whose names all stand somewhere
    integer :: i
    integer, allocatable :: still(:)
    still = [integer ::]
    do i = 1, size(waiting)
      if (is_known(waiting(i))) then
        call test(printed(waiting(i)))
      else
        still = [still, waiting(i)]
      end if
    end do
    waiting = still
  end subroutine test_what_is_known

  recursive function is_known(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: i
    answer = .true.
    associate (x => node_list(n))
      if (any(x%kind == [k_value, k_number, k_code, k_type])) answer = x%name(1:2) == 't_' .or. bound(x%name) > 0
      do i = 1, x%count
        answer = answer .and. is_known(x%part(i))
      end do
    end associate
  end function is_known

  ! The value at a place like p12, the second operand of the first operand of v, is what the node describes
  recursive subroutine match_node(n, place, type)
    integer, intent(in) :: n
    character(len=*), intent(in) :: place, type
    type(node) :: x
    integer :: i, k, first, order(3), parts
    character(len=:), allocatable :: own, operand_type, from
    x = node_list(n)
    own = type
    select case (x%kind)
    case (k_value)
      i = bound(x%name)
      if (i == 0) call bind(x%name, place, '')
      if (i > 0) call test(places(i)%c//' == '//place)
    case (k_number, k_literal, k_calculation)
      call test('code_of('//place//') == o_constant')
      i = 0
      if (x%kind == k_number) then
        i = bound(x%name)
        if (i == 0) call bind(x%name, number_at(place), type)
        if (i > 0) call test(places(i)%c//' == '//number_at(place))
      else
        call test(number_at(place)//' == '//printed(n))
      end if
    case (k_operation)
      if (x%name == 'compare') then
        if (place /= 'v') call test('is_comparison(code_of('//place//'))')
        call bind(node_list(x%part(1))%name, 'code_of('//place//')', '')
      else if (place /= 'v' .or. is_compared(x%name)) then
        call test('code_of('//place//') == '//trim(x%name))
      end if
      if (x%type > 0) then
        own = printed(x%type)
        call test('type_of('//place//') == '//own)
      end if
      from = 'from'//place(2:)
      operand_type = own
      if (x%of > 0) then
        associate (t => node_list(x%of))
          if (bound(t%name) == 0 .and. t%name(1:2) /= 't_') then
            call bind(t%name, from, '')
          else if (printed(x%of) /= from) then
            call test(from//' == '//printed(x%of))
          end if
        end associate
        operand_type = printed(x%of)
      else if (x%name(1:2) == 'o_' .and. is_compared(x%name)) then
        operand_type = from
      end if
      call test_what_is_known()
      first = merge(2, 1, x%name == 'compare')
      parts = x%count - first + 1
      order(:parts) = [(k, k=1, parts)]
      if (is_free(x)) then
        if (btest(swapped, free_nodes)) order(:2) = [2, 1]
        free_nodes = free_nodes + 1
      end if
      do i = 1, 3                                    ! constants rule out most values, other operations some
        do k = 1, parts
          if (i /= weight(node_list(x%part(first + order(k) - 1)))) cycle
          call match_node(x%part(first + order(k) - 1), operand_at(place, k), operand_type)
        end do
      end do
    end select
    call test_what_is_known()
  end subroutine match_node

  function is_compared(name) result(answer)
    character(len=*), intent(in) :: name
    logical :: answer
    answer = any(name == [character(len=24) :: 'o_equal', 'o_not_equal', 'o_less', 'o_less_equal', 'o_greater', 'o_greater_equal'])
  end function is_compared

  function is_free(x) result(answer)                 ! both orders can stand there. Constants always stand second
    type(node), intent(in) :: x
    logical :: answer
    answer = any(x%name == [character(len=24) :: 'o_add', 'o_multiply', 'o_and', 'o_or', 'o_xor', 'o_equal', 'o_not_equal'])
    if (answer) answer = weight(node_list(x%part(1))) > 1 .and. weight(node_list(x%part(2))) > 1
  end function is_free

  function weight(x) result(w)
    type(node), intent(in) :: x
    integer :: w
    w = 1
    if (x%kind == k_operation) w = 2
    if (x%kind == k_value) w = 3
  end function weight

  function operand_at(place, k) result(p)
    character(len=*), intent(in) :: place
    integer, intent(in) :: k
    character(len=:), allocatable :: p
    p = 'p'//place(2:)//achar(48 + k)
  end function operand_at

  function number_at(place) result(n)
    character(len=*), intent(in) :: place
    character(len=:), allocatable :: n
    n = 'n'//place(2:)
  end function number_at

  recursive function printed(n) result(c)            ! a number, type or condition as Fortran
    integer, intent(in) :: n
    character(len=:), allocatable :: c, a, b
    integer :: i
    associate (x => node_list(n))
      select case (x%kind)
      case (k_literal)
        c = decimal(x%n)//'_int64'
      case (k_value, k_number, k_code, k_type)
        c = trim(x%name)
        if (x%name(1:2) /= 't_') c = places(bound(x%name))%c
      case default
        if (x%count > 0) a = printed(x%part(1))
        if (x%count > 1) b = printed(x%part(2))
        select case (x%name)
        case ('+', '-', '*', '/', '==', '/=', '<', '<=', '>', '>=', '.or.')
          if (is_small(x%part(1)) .and. node_list(x%part(x%count))%kind == k_literal) b = decimal(node_list(x%part(2))%n)
          if (x%count == 1) c = '-'//a
          if (x%count == 2) c = a//' '//trim(x%name)//' '//b
          if (x%count == 2 .and. index('+-*/.or.', trim(x%name)) > 0) c = '('//c//')'
        case ('.not.')
          c = '.not. '//a
        case ('2**')
          c = 'ishft(1_int64, int('//a//'))'
        case default
          c = trim(x%name)//'('
          do i = 1, x%count
            c = c//printed(x%part(i))
            if (i < x%count) c = c//', '
          end do
          c = c//')'
        end select
      end select
    end associate
  end function printed

  function is_small(n) result(answer)                ! an integer of default kind
    integer, intent(in) :: n
    logical :: answer
    answer = any(node_list(n)%kind == [k_type, k_code]) .or. node_list(n)%name == 'type_bytes'
  end function is_small

  function decimal(n) result(c)
    integer(int64), intent(in) :: n
    character(len=:), allocatable :: c
    character(len=24) :: buffer
    write (buffer, '(i0)') n
    c = trim(buffer)
  end function decimal

  recursive function built(n, type) result(c)        ! the name of a value as the node describes it. What is missing is made
    integer, intent(in) :: n
    character(len=*), intent(in) :: type
    character(len=:), allocatable :: c, own, of, operand_type
    type(node) :: x
    type(text) :: part(3)
    integer :: i, k, first
    x = node_list(n)
    if (x%kind == k_value) then
      c = places(bound(x%name))%c
      return
    end if
    i = findloc(made_from, n, dim=1)
    if (i > 0) then
      c = made_name(i)%c
      return
    end if
    if (x%kind == k_number) then
      i = bound(x%name)
      if (types(i)%c == type) then                   ! the constant that is there
        c = 'p'//places(i)%c(2:)
        return
      end if
    end if
    if (x%kind /= k_operation) then
      call make(n, 'new_number('//type//', '//printed(n)//', v)', c)
      return
    end if
    own = type
    if (x%type > 0) own = printed(x%type)
    of = '0'
    operand_type = own
    if (x%of > 0) of = printed(x%of)
    if (x%of == 0 .and. is_compared(x%name)) of = 'from'
    if (x%of > 0 .or. is_compared(x%name)) operand_type = of
    if (x%name == 'moved_place') then
      call make(n, 'moved_place('//printed(x%part(1))//', '//printed(x%part(2))//', v)', c)
      return
    end if
    first = merge(2, 1, x%name == 'compare')
    part = text('0')
    do k = first, x%count
      if (x%name == 'c_select' .and. k == 3) operand_type = '0'
      part(k - first + 1)%c = built(x%part(k), operand_type)
    end do
    c = trim(x%name)
    if (x%name == 'compare') c = printed(x%part(1))
    call make(n, 'new_value('//c//', '//own//', '//part(1)%c//', '//part(2)%c//', '//part(3)%c//', '//of//', v)', c)
  end function built

  subroutine make(n, call, name)
    integer, intent(in) :: n
    character(len=*), intent(in) :: call
    character(len=:), allocatable, intent(out) :: name
    made = made + 1
    name = 'm'//achar(48 + made)
    call act(name//' = '//call)
    made_from = [made_from, n]
    made_name = [made_name, text(name)]
  end subroutine make

  ! ------ From tests and actions to a procedure

  subroutine write_procedure(list, root)
    type(match_list), intent(in) :: list
    character(len=*), intent(in) :: root
    integer, allocatable :: own(:)
    character(len=:), allocatable :: line
    integer :: i
    own = pack([(i, i=1, size(list%of))], list%of%root == root)
    body = ''
    loaded = [character(len=24) ::]
    declared = [character(len=24) ::]
    call write_group(list, own, 1)
    call write_text([character(len=100) :: '', '  subroutine '//procedure_name(root)//'(v, w)', '    integer, intent(in) :: v', &
      '    integer, intent(inout) :: w'])
    do i = 1, 2
      line = named(i == 2)
      if (line == '') cycle
      if (i == 1) call write_text(['    integer :: '//line])
      if (i == 2) call write_text(['    integer(int64) :: '//line])
    end do
    call write_text([body//'  end subroutine '//procedure_name(root)])
  end subroutine write_procedure

  function named(are_numbers) result(line)
    logical, intent(in) :: are_numbers
    character(len=:), allocatable :: line
    integer :: i
    line = ''
    do i = 1, size(declared)
      if (are_numbers .neqv. declared(i)(1:1) == 'n') cycle
      if (line /= '') line = line//', '
      line = line//trim(declared(i))
    end do
  end function named

  recursive subroutine write_group(list, own, depth)           ! rules that share the tests in front of this one
    type(match_list), intent(in) :: list
    integer, intent(in) :: own(:), depth
    integer :: i, k, known
    character(len=:), allocatable :: this
    i = 1
    do while (i <= size(own))
      associate (m => list%of(own(i)))
        if (depth > size(m%tests)) then
          do k = 1, size(m%actions)
            call put(depth, m%actions(k)%c)
          end do
          if (i < size(own)) then
            write (*, '(a,i0,a)') 'rule ', list%of(own(i + 1))%rule, ' never counts: '//trim(m%root)
            error stop 1
          end if
          if (depth > 1) call put(depth, 'return')
          return
        end if
        this = m%tests(depth)%c
      end associate
      k = i
      do while (k < size(own))
        if (size(list%of(own(k + 1))%tests) < depth) exit
        if (list%of(own(k + 1))%tests(depth)%c /= this) exit
        k = k + 1
      end do
      call load(depth, this)
      call write_line(depth, 'if ('//this//') then')
      known = size(loaded)
      call write_group(list, own(i:k), depth + 1)
      loaded = loaded(:known)
      call write_line(depth, 'end if')
      i = k + 1
    end do
  end subroutine write_group

  subroutine put(depth, line)
    integer, intent(in) :: depth
    character(len=*), intent(in) :: line
    call load(depth, line)
    if (line(1:1) == 'm') call declare(line(:index(line, ' ') - 1))
    call write_line(depth, line)
  end subroutine put

  subroutine write_line(depth, line)
    integer, intent(in) :: depth
    character(len=*), intent(in) :: line
    integer :: i
    i = 4 + 2*(depth - 1) + len(line)
    if (i <= 130) then
      body = body//repeat(' ', 2*depth + 2)//line//new_line('a')
    else
      i = index(line(:100), ', ', back=.true.)
      body = body//repeat(' ', 2*depth + 2)//line(:i)//' &'//new_line('a')//repeat(' ', 2*depth + 6)//line(i + 2:)//new_line('a')
    end if
  end subroutine write_line

  subroutine declare(name)
    character(len=*), intent(in) :: name
    if (all(declared /= name)) declared = [declared, [character(len=24) :: name]]
  end subroutine declare

  ! What a line names and no line in front of it has loaded
  subroutine load(depth, line)
    integer, intent(in) :: depth
    character(len=*), intent(in) :: line
    integer :: i, k
    i = 1
    do while (i <= len(line))
      k = verify(line(i:)//' ', 'abcdefghijklmnopqrstuvwxyz_0123456789') - 1
      if (k > 0) call load_name(depth, line(i:i + k - 1))
      i = i + k + 1
    end do
  end subroutine load

  recursive subroutine load_name(depth, name)
    integer, intent(in) :: depth
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: owner, line
    integer :: kind, last
    kind = index(name//' ', 'from')
    if (kind == 1 .and. verify(name(5:), '123') == 0) then
      line = 'a_of('//place_of(name(5:))//')'
      owner = name(5:)
    else if (name == 'type') then
      line = 'type_of(v)'
      owner = ''
    else if (len(name) > 1 .and. verify(name(2:), '123') == 0 .and. name(1:1) == 'n') then
      line = 'n_of('//place_of(name(2:))//')'
      owner = name(2:)
    else if (len(name) > 1 .and. verify(name(2:), '123') == 0 .and. name(1:1) == 'p') then
      last = len(name)
      line = achar(119 + index('123', name(last:last)))//'_of('//place_of(name(2:last - 1))//')'
      owner = name(2:last - 1)
    else
      return
    end if
    if (any(loaded == name)) return
    if (owner /= '') call load_name(depth, 'p'//owner)
    call declare(name)
    call write_line(depth, name//' = '//line)
    loaded = [loaded, [character(len=24) :: name]]
  end subroutine load_name

  function place_of(digits) result(p)
    character(len=*), intent(in) :: digits
    character(len=:), allocatable :: p
    p = 'p'//digits
    if (digits == '') p = 'v'
  end function place_of

end module written_rules
