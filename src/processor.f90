! What the processor has on which the program will run. A front end sets it before the first procedure. Nothing set: every x86-64
! processor, and loops ask at run time for more.
module processor
  implicit none
  private
  public :: argument_register, whole_register, real_register, kept, is_kept, is_changed_by_copy, is_spare, holds_reals
  logical, public :: is_arm64 = .false.              ! ARM with 64 bits, otherwise x86-64
  logical, public :: has_avx2 = .false.              ! and AVX: three operands, 32 bytes at once. No question at run time
  logical, public :: has_fma = .false.               ! a product and a sum with one rounding
  logical, public :: keeps_distance = .true.         ! r14 of x86-64 holds the distance to the data in memory, see a2_lines
  logical, public :: has_free_sums = .true.          ! the terms that `any_order` names can be added in any order
  logical, public :: has_free_zeros = .false.        ! +0 and -0 are the same
  logical, public :: inverts_divisors = .false.    ! x/y can be x*(1/y)
  logical, public :: rounds_products = .false.       ! also before a sum. Only `one_rounding` asks for one rounding of both

  ! Registers for values. Numbers from first_real on hold real numbers and lanes, those below whole numbers and addresses, and so do
  ! those behind last_real, which only ARM64 has. What is not listed serves within one operation or has a fixed task, see
  ! docs/optimiser.md
  integer, parameter, public :: registers_count = 57, first_real = 16
  integer, parameter :: last_real = 47
  integer, parameter, public :: first_slot = 64      ! places for values: registers, and from here on slots in memory
  integer, parameter, public :: most_candidates = 26           ! of one kind
  integer, parameter :: whole_of_arm64 = 19
  integer, parameter :: arm64_choice(whole_of_arm64) = [6, 7, 8, 9, 10, 11, 48, 49, 50, 51, 52, 53, 54, 12, 13, 55, 56, 3, 5]
  integer, parameter, public :: kept_count = 5
  integer, parameter :: x86_kept(kept_count) = [3, 5, 12, 13, 14]              ! rbx rbp r12 r13 r14
  integer, parameter :: arm64_kept(kept_count) = [3, 5, 55, 56, 14]            ! x27 x29 x23 x24, and no value has the last one
  integer, parameter :: whole_of_x86 = 12, real_of_x86 = 14    ! how many of them, in the order in which they are tried
  integer, parameter :: x86_choice(whole_of_x86) = [2, 6, 7, 8, 9, 10, 11, 12, 13, 3, 5, 14]

  ! The first arguments of a call, the others stand in memory. t0 to t3 of A2 and two more. The first one is also for the result
  integer, parameter, public :: register_arguments = 6
  integer, parameter :: x86_argument(register_arguments) = [8, 9, 10, 11, 6, 7]
  integer, parameter :: arm64_argument(register_arguments) = [8, 52, 53, 54, 6, 7]

contains

  pure function argument_register(k) result(r)       ! of parameter k = 0, 1, ...
    integer, intent(in) :: k
    integer :: r
    r = x86_argument(k + 1)
    if (is_arm64) r = arm64_argument(k + 1)
  end function argument_register

  pure function whole_register(k) result(r)          ! the one to try as number k, -1: no more
    integer, intent(in) :: k
    integer :: r
    r = -1
    if (is_arm64) then
      if (k <= whole_of_arm64) r = arm64_choice(k)
    else if (k < whole_of_x86 .or. k == whole_of_x86 .and. .not. keeps_distance) then
      r = x86_choice(k)
    end if
  end function whole_register

  pure function real_register(k, has_lanes) result(r)          ! has_lanes: the last one serves operations with several lanes
    integer, intent(in) :: k
    logical, intent(in) :: has_lanes
    integer :: r
    r = -1
    if (is_arm64) then
      if (k <= most_candidates) r = first_real + 1 + k
    else if (k < real_of_x86 .or. k == real_of_x86 .and. .not. has_lanes) then
      r = first_real + 1 + k
    end if
  end function real_register

  pure function kept(i) result(r)                    ! the registers that a call keeps
    integer, intent(in) :: i
    integer :: r
    r = x86_kept(i)
    if (is_arm64) r = arm64_kept(i)
  end function kept

  pure function is_kept(r) result(answer)            ! by calls
    integer, intent(in) :: r
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, kept_count
      if (r == kept(i)) answer = .true.
    end do
  end function is_kept

  pure function is_changed_by_copy(r) result(answer) ! copy_memory and clear_memory: rsi and rdi
    integer, intent(in) :: r
    logical :: answer
    answer = (r == 6 .or. r == 7) .and. .not. is_arm64
  end function is_changed_by_copy

  pure function is_spare(r) result(answer)           ! rdx: some operations change it, see leaves_spare in registers.f90
    integer, intent(in) :: r
    logical :: answer
    answer = r == 2 .and. .not. is_arm64
  end function is_spare

  pure function holds_reals(r) result(answer)
    integer, intent(in) :: r
    logical :: answer
    answer = r >= first_real .and. r <= last_real
  end function holds_reals

end module processor
