!> author: Shion Shimizu
! date: 2026-12-26
! summary: Times, force weights and substep counter of
!   AbstractSingleStepSDAlgorithm2_, through SingleSolveSDAlgorithm2_
!
!- Test 1: before Initiate there is no substep. After it, collocation
!  with theta = 1.4 has one substep; its unknown and its force belong
!  to tn + theta dt.
!- Test 2: the generalized-alpha method writes the balance at
!  tn + (1 - alphaF) dt. With the force evaluation "interpolate",
!  rhs_f1 = alphaF and rhs_f2 = 1 - alphaF. With "evaluate", rhs_f1 = 0
!  and rhs_f2 = 1.
!- Test 3: SetForceEvaluation takes the first letter in any case, and
!  marks the object as not initiated.
!- Test 4: with one substep, UpdateCurrentSubstep returns to substep 1.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: dt = 0.1_DFP
REAL(DFP), PARAMETER :: tn = 2.0_DFP
TYPE(SingleSolveSDAlgorithm2_) :: obj

! Test 1: collocation
CALL obj%CollocationMethod()
CALL OK(obj%GetTotalSubstep() .EQ. 0, "before Initiate: no substep")
CALL obj%Initiate(dt)
CALL OK(obj%GetTotalSubstep() .EQ. 1, "after Initiate: one substep")
CALL OK(ABS(obj%GetSubstepTime(tn, 1) - 2.14_DFP) .LT. tol, &
        "GetSubstepTime = tn + theta dt")
CALL OK(ABS(obj%GetForceTime(tn, 1) - 2.14_DFP) .LT. tol, &
        "GetForceTime = tn + theta dt")

! Test 2: generalized-alpha, alphaF = 4/9
BLOCK
  REAL(DFP) :: af

  af = 0.8_DFP / 1.8_DFP
  CALL obj%GeneralizedAlphaMethod()
  CALL obj%Initiate(dt)
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "force evaluation I")
  CALL OK(ABS(obj%GetSubstepTime(tn, 1) - 2.1_DFP) .LT. tol, &
          "GetSubstepTime = tn + dt")
  CALL OK(ABS(obj%GetForceTime(tn, 1) - (tn + (1.0_DFP - af) * dt)) &
          .LT. tol, "GetForceTime = tn + (1 - alphaF) dt")
  CALL OK(ABS(obj%rhs_f1(1) - af) .LT. tol .AND. &
          ABS(obj%rhs_f2(1) - (1.0_DFP - af)) .LT. tol, &
          "interpolate: rhs_f1 = alphaF, rhs_f2 = 1 - alphaF")

  ! Test 3: SetForceEvaluation
  CALL obj%SetForceEvaluation("EVALUATE")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "force evaluation E")
  CALL OK(.NOT. obj%IsInitiated(), "SetForceEvaluation: not initiated")
  CALL obj%Initiate(dt)
  CALL OK(ABS(obj%rhs_f1(1)) .LT. tol .AND. &
          ABS(obj%rhs_f2(1) - 1.0_DFP) .LT. tol, &
          "evaluate: rhs_f1 = 0, rhs_f2 = 1")
END BLOCK

! Test 4: substep counter
CALL OK(obj%GetCurrentSubstep() .EQ. 1, "current substep = 1")
CALL obj%UpdateCurrentSubstep()
CALL OK(obj%GetCurrentSubstep() .EQ. 1, &
        "after the last substep: substep 1 again")

END PROGRAM main
