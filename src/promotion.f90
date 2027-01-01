! Local variables and parameters whose address only serves to load and store them become values. A part of a variable with its own
! place and size, such as a component, is a piece and counts alone.
module promotion
  use, intrinsic :: iso_fortran_env, only: int64
  use ir, only: type_bytes, type_is_real, t_u64, o_constant, o_local, o_parameter, o_load, o_store, o_convert
  use values, only: values_count, code_of, type_of, x_of, y_of, z_of, n_of, a_of, block_of, next_of, same_as, operand, &
                    operand_from, first_of, end_value, order, block_count, variables, variable_offset, variable_bytes, &
                    variable_is_shared, only_variable_at, returns_twice, final_value, make_value, link_first, link_before, unlink, &
                    new_operands, grow, grow_long, has_list, resolve, c_phi, c_bits
  use edges, only: sequence, reached_count, above, before_first, before_count, before
  implicit none
  private
  public :: promote_variables, find_shared, is_shared, owner_of

  integer :: owners                                  ! variables, and behind them parameters 0, 1, ...
  logical, allocatable :: is_shared(:)               ! the address of the owner is used otherwise
  logical :: whole_parameters
  logical :: whole_own, whole_frame                  ! the address of all shared variables, or of all, is used

  integer :: pieces
  integer, allocatable :: piece_first(:)             ! for each owner
  integer, allocatable :: piece_next(:), piece_bytes(:), piece_type(:), piece_owner(:), first_use(:), last_use(:)
  integer(int64), allocatable :: piece_offset(:)
  integer, allocatable :: mixed(:)                   ! 1: another piece overlaps
  integer, allocatable :: next_use(:)                ! for each load and store: the next one of its piece, in the sequence

  integer, allocatable :: border_first(:), border_next(:), border_block(:)     ! where the reign of a block as dominator ends
  integer :: borders
  ! For each block, valid if the stamp is that of the present piece
  integer, allocatable :: value_out(:), out_stamp(:), value_in(:), in_stamp(:), store_stamp(:), phi_of(:), phi_stamp(:)
  integer, allocatable :: waiting(:)
  integer :: stamp, first_value            ! first_value: of the piece at the start of the procedure
  !$omp threadprivate(owners, is_shared, whole_parameters, whole_own, whole_frame, pieces, piece_first, piece_next, piece_bytes)
  !$omp threadprivate(piece_type, piece_owner, first_use, last_use, piece_offset, mixed, next_use, border_first, border_next)
  !$omp threadprivate(border_block, borders, value_out, out_stamp, value_in, in_stamp, store_stamp, phi_of, phi_stamp, waiting)
  !$omp threadprivate(stamp, first_value)

contains

  function place_of(v) result(n)                     ! of a load or store in its owner
    integer, intent(in) :: v
    integer(int64) :: n
    n = n_of(x_of(v)) + n_of(v)
    if (code_of(x_of(v)) == o_local) n = n - variable_offset(a_of(x_of(v)))
  end function place_of

  subroutine promote_variables(is_changed)
    logical, intent(out) :: is_changed
    integer :: p, i
    is_changed = .false.
    call find_shared()
    call find_pieces()
    if (pieces == 0) return
    call grow(value_out, block_count)
    call grow(out_stamp, block_count)
    call grow(value_in, block_count)
    call grow(in_stamp, block_count)
    call grow(store_stamp, block_count)
    call grow(phi_of, block_count)
    call grow(phi_stamp, block_count)
    call grow(waiting, block_count)
    call grow(border_first, block_count)
    do i = 1, block_count
      out_stamp(i) = 0
      in_stamp(i) = 0
      store_stamp(i) = 0
      phi_stamp(i) = 0
    end do
    stamp = 0
    call find_borders()
    do p = 1, pieces
      if (mixed(p) == 1) cycle
      if (piece_owner(p) > variables .and. first_use(p) == last_use(p) .and. code_of(first_use(p)) == o_load) then
        if (block_of(first_use(p)) == order(1)) cycle          ! a parameter that is loaded once at the start
      end if
      call replace_piece(p)
      is_changed = .true.
    end do
  end subroutine promote_variables

  ! ------ Which ones

  function owner_of(v) result(k)                     ! 0: v is not such an address
    integer, intent(in) :: v
    integer :: k
    k = 0
    if (v == 0) return
    if (code_of(v) == o_local) k = a_of(v)
    if (code_of(v) == o_parameter) k = variables + 1 + a_of(v)
  end function owner_of

  subroutine share(v)
    integer, intent(in) :: v
    integer :: k
    if (v == 0) return
    if (code_of(v) == o_parameter) whole_parameters = .true.      ! the others follow it in memory
    if (code_of(v) /= o_local) return
    k = a_of(v)
    if (k == 0) whole_own = .true.
    if (k > 0) is_shared(k) = .true.
  end subroutine share

  subroutine find_shared()
    integer :: i, b, v, k, highest
    highest = 0
    do i = 1, values_count
      if (code_of(i) == o_parameter) highest = max(highest, a_of(i) + 1)
    end do
    owners = variables + highest
    if (allocated(is_shared)) then
      if (size(is_shared) < owners) deallocate (is_shared)
    end if
    if (.not. allocated(is_shared)) allocate (is_shared(2*owners + 100))
    do i = 1, owners
      is_shared(i) = .false.
    end do
    whole_parameters = returns_twice
    whole_own = .false.
    whole_frame = returns_twice
    do i = 1, reached_count
      b = sequence(i)
      v = first_of(b)
      do while (v > 0)
        call resolve(v)
        if (code_of(v) == o_load .or. code_of(v) == o_store) then
          call check_range(v)
          call share(y_of(v))
        else if (has_list(code_of(v))) then
          do k = x_of(v), x_of(v) + y_of(v) - 1
            call share(operand(k))
          end do
        else
          call share(x_of(v))
          call share(y_of(v))
        end if
        call share(z_of(v))
        v = next_of(v)
      end do
      end_value(b) = final_value(end_value(b))
      call share(end_value(b))
    end do
    do i = 1, variables
      if (whole_frame .or. whole_own .and. variable_is_shared(i)) is_shared(i) = .true.
    end do
    do i = variables + 1, owners
      if (whole_parameters) is_shared(i) = .true.
    end do
  end subroutine find_shared

  subroutine check_range(v)                          ! a load or store beyond its variable
    integer, intent(in) :: v
    integer :: k
    integer(int64) :: n
    if (code_of(x_of(v)) == o_local) then
      k = a_of(x_of(v))
      if (k == 0) then
        whole_own = .true.
        return
      end if
      n = place_of(v)
      if (n < 0 .or. n + type_bytes(type_of(v)) > variable_bytes(k)) whole_frame = .true.
    else if (code_of(x_of(v)) == o_parameter) then
      n = place_of(v)
      if (n < 0 .or. n + type_bytes(type_of(v)) > 8) whole_parameters = .true.
    end if
  end subroutine check_range

  subroutine find_pieces()
    integer :: i, b, v, k, p
    pieces = 0
    call grow(piece_first, owners + 1)
    call grow(next_use, values_count + 1)
    do i = 1, owners
      piece_first(i) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      v = first_of(b)
      do while (v > 0)
        if (code_of(v) == o_load .or. code_of(v) == o_store) then
          k = owner_of(x_of(v))
          if (k > 0) then
            if (.not. is_shared(k)) then
              call find_piece(k, place_of(v), type_of(v), p)
              next_use(v) = 0
              if (last_use(p) > 0) next_use(last_use(p)) = v
              if (last_use(p) == 0) first_use(p) = v
              last_use(p) = v
            end if
          end if
        end if
        v = next_of(v)
      end do
    end do
  end subroutine find_pieces

  subroutine find_piece(k, offset, type, p)
    integer, intent(in) :: k, type
    integer(int64), intent(in) :: offset
    integer, intent(out) :: p
    integer :: q, bytes, is_mixed
    bytes = type_bytes(type)
    p = piece_first(k)
    do while (p > 0)
      if (piece_offset(p) == offset .and. piece_bytes(p) == bytes) return
      p = piece_next(p)
    end do
    is_mixed = 0
    q = piece_first(k)
    do while (q > 0)
      if (piece_offset(q) < offset + bytes .and. offset < piece_offset(q) + piece_bytes(q)) then
        mixed(q) = 1
        is_mixed = 1
      end if
      q = piece_next(q)
    end do
    pieces = pieces + 1
    p = pieces
    call grow(piece_next, p)
    call grow(piece_bytes, p)
    call grow(piece_type, p)
    call grow(piece_owner, p)
    call grow(first_use, p)
    call grow(last_use, p)
    call grow_long(piece_offset, p)
    call grow(mixed, p)
    piece_next(p) = piece_first(k)
    piece_first(k) = p
    piece_bytes(p) = bytes
    piece_type(p) = type
    piece_owner(p) = k
    first_use(p) = 0
    last_use(p) = 0
    piece_offset(p) = offset
    mixed(p) = is_mixed
  end subroutine find_piece

  ! ------ Values instead of memory. A phi stands where the values of two ways meet, after Cytron and others, Efficiently
  ! Computing Static Single Assignment Form and the Control Dependence Graph, 1991

  subroutine find_borders()
    integer :: i, k, b, p
    borders = 0
    do i = 1, block_count
      border_first(i) = 0
    end do
    do i = 1, reached_count
      b = sequence(i)
      if (before_count(b) < 2) cycle
      do k = before_first(b), before_first(b) + before_count(b) - 1
        p = before(k)
        do while (p /= above(b) .and. p > 0)
          borders = borders + 1
          call grow(border_next, borders)
          call grow(border_block, borders)
          border_block(borders) = b
          border_next(borders) = border_first(p)
          border_first(p) = borders
          p = above(p)
        end do
      end do
    end do
  end subroutine find_borders

  subroutine replace_piece(p)
    integer, intent(in) :: p
    integer :: v, next, b, stores, phis, count, k, i, x
    logical :: needs_phis
    stamp = stamp + 1
    first_value = 0
    stores = 0
    needs_phis = .false.
    v = first_use(p)
    do while (v > 0)
      b = block_of(v)
      if (code_of(v) == o_store) then
        if (store_stamp(b) /= stamp) then
          store_stamp(b) = stamp
          stores = stores + 1
          waiting(stores) = b
        end if
      else if (store_stamp(b) /= stamp) then
        needs_phis = .true.                          ! the value comes from another block
      end if
      v = next_use(v)
    end do
    phis = 0
    if (needs_phis) call place_phis(p, stores, phis)
    v = first_use(p)
    do while (v > 0)
      next = next_use(v)
      b = block_of(v)
      if (code_of(v) == o_store) then
        x = cast(final_value(y_of(v)), type_of(v), piece_type(p), v)
        value_out(b) = x
        out_stamp(b) = stamp
      else
        if (out_stamp(b) == stamp) x = value_out(b)
        if (out_stamp(b) /= stamp) x = value_before(p, b)
        k = cast(final_value(x), piece_type(p), type_of(v), v)
        same_as(v) = k                               ! behind the call, because the array can move
      end if
      call unlink(v)
      v = next
    end do
    count = phis
    do while (count > 0)                             ! phis are linked by z_of
      v = count
      b = block_of(v)
      i = 0
      do k = before_first(b), before_first(b) + before_count(b) - 1
        if (out_stamp(before(k)) == stamp) x = value_out(before(k))
        if (out_stamp(before(k)) /= stamp) x = value_before(p, before(k))
        operand(x_of(v) + i) = x
        operand_from(x_of(v) + i) = before(k)
        i = i + 1
      end do
      count = z_of(v)
      z_of(v) = 0
    end do
  end subroutine replace_piece

  subroutine place_phis(p, stores, phis)
    integer, intent(in) :: p, stores
    integer, intent(inout) :: phis                   ! the last one
    integer :: count, b, k, d, v
    count = stores
    do while (count > 0)
      b = waiting(count)
      count = count - 1
      k = border_first(b)
      do while (k > 0)
        d = border_block(k)
        if (phi_stamp(d) /= stamp) then
          phi_stamp(d) = stamp
          v = make_value(c_phi, piece_type(p), new_operands(before_count(d)), before_count(d), 0_int64)
          call link_first(d, v)
          phi_of(d) = v
          z_of(v) = phis
          phis = v
          if (store_stamp(d) /= stamp) then
            store_stamp(d) = stamp
            count = count + 1
            waiting(count) = d
          end if
        end if
        k = border_next(k)
      end do
    end do
  end subroutine place_phis

  function value_before(p, b) result(v)              ! of the piece at the beginning of block b
    integer, intent(in) :: p, b
    integer :: v, d, k, next
    v = 0
    d = b
    do while (d > 0)
      if (phi_stamp(d) == stamp) then
        v = phi_of(d)
        exit
      end if
      if (in_stamp(d) == stamp) then
        v = value_in(d)
        exit
      end if
      d = above(d)
      if (d == 0) exit
      if (out_stamp(d) == stamp) then
        v = value_out(d)
        exit
      end if
    end do
    if (v == 0) v = value_at_start(p)
    k = b                                            ! the way is not searched again
    do while (k /= d .and. k > 0)
      in_stamp(k) = stamp
      value_in(k) = v
      next = above(k)
      k = next
    end do
  end function value_before

  function value_at_start(p) result(v)
    integer, intent(in) :: p
    integer :: v, address
    if (first_value == 0) then
      if (piece_owner(p) <= variables) then
        first_value = make_value(o_constant, piece_type(p), 0, 0, 0_int64)
        call link_first(order(1), first_value)
      else
        address = make_value(o_parameter, t_u64, 0, 0, 0_int64)
        a_of(address) = piece_owner(p) - variables - 1
        first_value = make_value(o_load, piece_type(p), address, 0, piece_offset(p))
        call link_first(order(1), first_value)
        call link_first(order(1), address)
      end if
    end if
    v = first_value
  end function value_at_start

  function cast(v, from, to, place) result(w)        ! place: value before which a new one stands
    integer, intent(in) :: v, from, to, place
    integer :: w, old
    old = from                                       ! the arrays can move
    w = v
    if (from == to) return
    if (type_is_real(from) .or. type_is_real(to)) then
      w = make_value(c_bits, to, v, 0, 0_int64)
    else
      if (type_bytes(to) >= 4) return
      w = make_value(o_convert, to, v, 0, 0_int64)
    end if
    a_of(w) = old
    call link_before(w, place)
  end function cast

end module promotion
