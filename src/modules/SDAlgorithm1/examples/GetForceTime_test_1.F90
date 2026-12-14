!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: GetForceTime of SDAlgorithm1_
!
! GetForceTime(t) returns t + forceTime * dt, with forceTime = alpha and
! dt from the last Initiate.
!
!- alpha = 0.75, dt = 0.2: GetForceTime(1) = 1.15.
!- The result does not depend on the force evaluation option.
!- After Initiate(dt = 0.4): GetForceTime(1) = 1.3.
!- alpha = 1 (backward Euler): the force time is the end of the step.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm1_) :: obj

CALL obj%AlphaMethod(alpha=0.75_DFP)

! Test 1: interpolate, alpha = 0.75 and dt = 0.2
BLOCK
  CALL obj%Initiate(dt=0.2_DFP)
  CALL OK(ABS(obj%GetForceTime(1.0_DFP) - 1.15_DFP) .LT. tol, &
          "interpolate: GetForceTime(1) = 1.15")
END BLOCK

! Test 2: evaluate gives the same force time
BLOCK
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%Initiate(dt=0.2_DFP)
  CALL OK(ABS(obj%GetForceTime(1.0_DFP) - 1.15_DFP) .LT. tol, &
          "evaluate: GetForceTime(1) = 1.15")
END BLOCK

! Test 3: a new dt changes the force time
BLOCK
  CALL obj%Initiate(dt=0.4_DFP)
  CALL OK(ABS(obj%GetForceTime(1.0_DFP) - 1.3_DFP) .LT. tol, &
          "dt = 0.4: GetForceTime(1) = 1.3")
END BLOCK

! Test 4: backward Euler evaluates the force at t(n+1)
BLOCK
  CALL obj%AlphaMethod(alpha=1.0_DFP)
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%GetForceTime(2.0_DFP) - 2.1_DFP) .LT. tol, &
          "alpha = 1: GetForceTime(2) = 2.1")
END BLOCK

END PROGRAM main
