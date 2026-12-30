! What the processor has on which the program will run. A front end sets it before the first procedure. Nothing set: every x86-64
! processor, and loops ask at run time for more.
module processor
  implicit none
  private
  public :: whole_register, real_register, is_kept, is_changed_by_copy
  logical, public :: is_arm64 = .false.              ! ARM with 64 bits, otherwise x86-64
  logical, public :: has_avx2 = .false.              ! and AVX: three operands, 32 bytes at once. No question at run time
  logical, public :: has_fma = .false.               ! a product and a sum with one rounding
  logical, public :: has_free_sums = .true.          ! the terms that `any_order` names can be added in any order

  ! Registers for values. Numbers from first_real on hold real numbers and lanes, those below whole numbers and addresses. What is
  ! not listed serves within one operation or has a fixed task, see docs/optimiser.md
  integer, parameter, public :: registers_count = 32, first_real = 16
  integer, parameter, public :: most_candidates = 14           ! of one kind
  integer, parameter :: whole_choice(10) = [6, 7, 8, 9, 10, 11, 12, 13, 3, 5]            ! in the order in which they are tried

contains

  pure function whole_register(k) result(r)          ! the one to try as number k, -1: no more
    integer, intent(in) :: k
    integer :: r
    r = -1
    if (k <= size(whole_choice)) r = whole_choice(k)
  end function whole_register

  pure function real_register(k, has_lanes) result(r)          ! has_lanes: the last one serves operations with several lanes
    integer, intent(in) :: k
    logical, intent(in) :: has_lanes
    integer :: r
    r = -1
    if (k < most_candidates .or. .not. has_lanes) r = first_real + 1 + k
  end function real_register

  pure function is_kept(r) result(answer)            ! by calls: rbx and rbp
    integer, intent(in) :: r
    logical :: answer
    answer = r == 3 .or. r == 5
  end function is_kept

  pure function is_changed_by_copy(r) result(answer) ! copy_memory and clear_memory: rsi and rdi
    integer, intent(in) :: r
    logical :: answer
    answer = r == 6 .or. r == 7
  end function is_changed_by_copy

end module processor
