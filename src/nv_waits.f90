! How long the instructions of an NVIDIA card wait for each other. The card itself does not check it: whoever reads a result too
! early gets the old content of the register.
!
! - The result of most instructions is there after a fixed number of clocks. The instruction in front says how many pass.
! - Loads, conversions and some functions take as long as they take. They open one of six barriers, and who needs the result, or
!   writes to a register that they still read, waits for it.
!
! Facts from: Mesa 26.3.3, src/nouveau/compiler/nak/sm70.rs and calc_instr_deps.rs (MIT): no waiting time of this generation is
! longer than 30 clocks, and who opens a barrier needs 2 clocks before somebody can wait for it.
module nv_waits
  use nv_instructions, only: nv_instruction, pause, no_barrier, all_barriers, no_register
  implicit none
  private
  public :: set_waits

  integer, parameter :: clocks_of_a_result = 30, clocks_of_a_barrier = 2, most_clocks = 15
  integer, parameter :: barriers = 6

contains

  ! is_goal: a jump leads to this instruction. place: where each instruction of list stands in ready, which has pauses in between
  subroutine set_waits(list, count, is_goal, ready, ready_count, place)
    type(nv_instruction), intent(in) :: list(:)
    integer, intent(in) :: count
    logical, intent(in) :: is_goal(:)
    type(nv_instruction), allocatable, intent(out) :: ready(:)
    integer, intent(out) :: ready_count
    integer, allocatable, intent(out) :: place(:)
    type(nv_instruction) :: x
    integer :: result_at(0:no_register), predicate_at(0:7)             ! clock from which on it can be read
    integer :: writer(0:no_register)                 ! barrier of who still writes to it
    integer :: readers(0:no_register)                ! barriers of all that still read it, one bit for each
    integer :: opened_at(0:barriers - 1)
    integer :: i, k, r, now, next, room
    allocate (place(count))
    room = 4*count
    allocate (ready(room))
    ready_count = 0
    now = 0
    next = 0
    call forget_all()
    do i = 1, count
      x = list(i)
      x%waits = 0
      if (is_goal(i)) x%waits = all_barriers
      if (x%jumps .or. is_goal(i)) next = max(next, maxval(result_at), maxval(predicate_at))
      if (x%jumps) x%waits = all_barriers
      do k = 1, size(x%from)
        do r = x%from(k), x%from(k) + x%from_count(k) - 1
          next = max(next, result_at(r))
          if (writer(r) /= no_barrier) x%waits = ior(x%waits, ishft(1, writer(r)))
        end do
      end do
      do r = x%to, x%to + x%to_count - 1
        next = max(next, result_at(r))
        if (writer(r) /= no_barrier) x%waits = ior(x%waits, ishft(1, writer(r)))
        x%waits = ior(x%waits, readers(r))
      end do
      do k = 0, 6
        if (btest(ior(x%p_from, x%p_to), k)) next = max(next, predicate_at(k))
      end do
      if (x%is_open_ended) then
        if (x%to_count > 0) call open_barrier(x%for_result)
        if (sum(x%from_count) > 0) call open_barrier(x%for_sources)
      end if
      do k = 0, barriers - 1
        if (btest(x%waits, k)) call forget(k)
      end do
      if (ready_count > 0) call let_pass(next - now)
      now = next
      next = now + 1
      if (x%jumps .or. is_goal(i)) then
        result_at = 0
        predicate_at = 0
      end if
      if (x%is_open_ended) then
        next = now + clocks_of_a_barrier
        do r = x%to, x%to + x%to_count - 1
          writer(r) = x%for_result
        end do
        do k = 1, size(x%from)
          do r = x%from(k), x%from(k) + x%from_count(k) - 1
            readers(r) = ibset(readers(r), x%for_sources)
          end do
        end do
        if (x%for_result /= no_barrier) opened_at(x%for_result) = now
        if (x%for_sources /= no_barrier) opened_at(x%for_sources) = now
      else
        do r = x%to, x%to + x%to_count - 1
          result_at(r) = now + clocks_of_a_result
        end do
      end if
      do k = 0, 6
        if (btest(x%p_to, k)) predicate_at(k) = now + clocks_of_a_result
      end do
      ready_count = ready_count + 1
      ready(ready_count) = x
      place(i) = ready_count
    end do

  contains

    subroutine forget_all()
      result_at = 0
      predicate_at = 0
      writer = no_barrier
      readers = 0
      opened_at = -1
    end subroutine forget_all

    subroutine forget(barrier)
      integer, intent(in) :: barrier
      where (writer == barrier) writer = no_barrier
      readers = ibclr(readers, barrier)
      if (barrier /= x%for_result .and. barrier /= x%for_sources) opened_at(barrier) = -1
    end subroutine forget

    subroutine open_barrier(barrier)                 ! a free one, or the oldest, for which this instruction then waits
      integer, intent(out) :: barrier
      integer :: b, oldest
      barrier = no_barrier
      oldest = -1
      do b = 0, barriers - 1
        if (b == x%for_result) cycle
        if (oldest < 0) oldest = b
        if (opened_at(b) < opened_at(oldest)) oldest = b
      end do
      if (opened_at(oldest) >= 0) x%waits = ior(x%waits, ishft(1, oldest))
      barrier = oldest
    end subroutine open_barrier

    subroutine let_pass(clocks)                      ! between the last instruction and the next one
      integer, intent(in) :: clocks
      integer :: rest
      rest = clocks
      ready(ready_count)%clocks = min(rest, most_clocks)
      rest = rest - ready(ready_count)%clocks
      do while (rest > 0)
        ready_count = ready_count + 1
        ready(ready_count) = pause()
        ready(ready_count)%clocks = min(rest, most_clocks)
        rest = rest - ready(ready_count)%clocks
      end do
    end subroutine let_pass

  end subroutine set_waits

end module nv_waits
