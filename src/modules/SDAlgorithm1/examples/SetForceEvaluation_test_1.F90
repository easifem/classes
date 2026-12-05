!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Force evaluation of SDAlgorithm1_
!
! The alpha method with alpha = 0.5 and dt = 0.1 writes the balance at
! the force time tn + 0.5 dt.
!
!- Interpolate (default): rhs_f1 = 0.5 and rhs_f2 = 0.5.
!- Evaluate: rhs_f1 = 0 and rhs_f2 = 1. SetForceEvaluation marks the
!  object as not initiated.
!- GetForceTime(1.0) = 1.05.

PROGRAM main
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(SDAlgorithm1_) :: obj

CALL obj%AlphaMethod(alpha=0.5_DFP)

! Test 1: interpolate is the default
BLOCK
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "default is interpolate")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%rhs_f1 - 0.5_DFP) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 0.5_DFP) .LT. tol, "interpolate: rhs_f")
END BLOCK

! Test 2: evaluate
BLOCK
  CALL obj%SetForceEvaluation("evaluate")
  CALL OK(.NOT. obj%IsInitiated(), "evaluate: not initiated")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "evaluate: E")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ABS(obj%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol, "evaluate: rhs_f")
  CALL OK(ABS(obj%GetForceTime(1.0_DFP) - 1.05_DFP) .LT. tol, &
          "GetForceTime(1.0) = 1.05")
END BLOCK

! Test 3: the option is case insensitive
BLOCK
  CALL obj%SetForceEvaluation("Interpolate")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "Interpolate: I")
END BLOCK

END PROGRAM main
