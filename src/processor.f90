! What the processor has on which the program will run. A front end sets it before the first procedure. Nothing set: every x86-64
! processor, and loops ask at run time for more.
module processor
  implicit none
  private
  logical, public :: has_avx2 = .false.              ! and AVX: three operands, 32 bytes at once. No question at run time
  logical, public :: has_fma = .false.               ! a product and a sum with one rounding
  logical, public :: has_free_sums = .true.          ! the terms that `any_order` names can be added in any order

end module processor
