!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: MakeZeros of SDAlgorithm1_
!
! MakeZeros sets each zero flag to true where the matching coefficient
! is zero. Here the coefficients are set by hand, so the test shows the
! flags of every coefficient.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SDAlgorithm1_) :: obj

! Test 1: flags follow the coefficients set by hand
BLOCK
  obj%tanmat = [1.0_DFP, 0.0_DFP]
  obj%rhs_u1 = [0.0_DFP, 2.0_DFP]
  obj%rhs_v1 = [3.0_DFP, 4.0_DFP]
  obj%rhs_f1 = 0.0_DFP
  obj%rhs_f2 = 1.0_DFP
  obj%dis = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  obj%vel = [1.0_DFP, 0.0_DFP, 1.0_DFP]
  obj%initialGuess = [0.0_DFP, 0.0_DFP]

  CALL obj%MakeZeros()

  CALL OK(ALL(obj%tanmat_zero .EQV. [.FALSE., .TRUE.]), "tanmat_zero")
  CALL OK(ALL(obj%rhs_u1_zero .EQV. [.TRUE., .FALSE.]), "rhs_u1_zero")
  CALL OK(.NOT. ANY(obj%rhs_v1_zero), "rhs_v1_zero")
  CALL OK(obj%rhs_f1_zero, "rhs_f1_zero")
  CALL OK(.NOT. obj%rhs_f2_zero, "rhs_f2_zero")
  CALL OK(ALL(obj%dis_zero .EQV. [.TRUE., .FALSE., .TRUE.]), "dis_zero")
  CALL OK(ALL(obj%vel_zero .EQV. [.FALSE., .TRUE., .FALSE.]), "vel_zero")
  CALL OK(ALL(obj%initialGuess_zero), "initialGuess_zero")
END BLOCK

! Test 2: a nonzero value clears the flag again
BLOCK
  obj%tanmat(2) = 0.5_DFP
  CALL obj%MakeZeros()
  CALL OK(.NOT. ANY(obj%tanmat_zero), "tanmat_zero after change")
END BLOCK

END PROGRAM main
