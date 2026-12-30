! Loops whose rounds do not depend on each other do several rounds at once, see docs/optimiser.md.
!
! A loop of one block that counts its rounds down gets a second one in front of it, which handles as many elements at once as fit
! into 32 bytes. What is left goes through the loop as it was. Each number gets as few bytes as it needs: often the range of the
! operands shows that 16 or 32 bits are enough, although the program calculates with 64.
module vectors
  use values, only: end_kind, to_1, to_2, wide_name, e_branch
  use edges, only: sequence, reached_count, loop_head
  use loops, only: front_of
  use processor, only: is_arm64
  use vector_loops, only: widest, r_fixed, are_counted, rest, limit, find_counter, count_uses, role_of, find_roles
  use vector_lanes, only: choose_lanes
  use vector_places, only: find_dependences
  use vector_code, only: build
  implicit none
  private
  public :: make_vectors

contains

  subroutine make_vectors(is_changed)                ! fronts of loops are known
    logical, intent(out) :: is_changed
    integer :: i, h, count
    logical :: fits
    is_changed = .false.
    if (wide_name == 0) return
    widest = 32
    if (is_arm64) widest = 16
    are_counted = .false.
    count = reached_count
    do i = 1, count
      h = sequence(i)
      if (loop_head(h) /= h .or. end_kind(h) /= e_branch) cycle
      if (to_1(h) /= h .and. to_2(h) /= h) cycle
      if (front_of(h) == 0) cycle
      call find_counter(h, fits)
      if (.not. fits) cycle
      if (.not. are_counted) call count_uses()
      call find_roles(h, fits)
      if (fits .and. rest == 0) fits = role_of(limit, h) == r_fixed
      if (fits) call choose_lanes(h, fits)
      if (fits) call find_dependences(h, fits)
      if (.not. fits) cycle
      call build(h)
      is_changed = .true.
    end do
  end subroutine make_vectors

end module vectors
