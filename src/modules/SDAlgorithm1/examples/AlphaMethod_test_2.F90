!> author: Shion Shimizu
! date: 2026-12-17
! summary: AlphaMethod of SDAlgorithm1_ keeps the force evaluation option
!
! The result must not depend on the order of SetForceEvaluation and
! AlphaMethod. With the evaluate option and alpha = 0.5, Initiate gives
! rhs_f1 = 0 and rhs_f2 = 1. With the interpolate option it gives
! rhs_f1 = rhs_f2 = 0.5. DEALLOCATE still resets the option.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, dt = 0.1_DFP
TYPE(SDAlgorithm1_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the option is set before the method
BLOCK
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%AlphaMethod(alpha=0.5_DFP)
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "option before: kept")
  CALL obj%Initiate(dt=dt)
  CALL OK(ABS(obj%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol, "option before: rhs_f")
END BLOCK

! Test 2: a second call of AlphaMethod keeps it and resets the rest
BLOCK
  CALL obj%AlphaMethod(alpha=1.0_DFP)
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "second call: kept")
  CALL OK(.NOT. obj%IsInitiated(), "second call: not initiated")
  CALL OK(ABS(obj%dt) .LT. tol, "second call: dt = 0")
  CALL OK(ALL(ABS(obj%tanmat) .LT. tol), "second call: tanmat = 0")
END BLOCK

! Test 3: the option is set after the method
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%AlphaMethod(alpha=0.5_DFP)
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%Initiate(dt=dt)
  CALL OK(ABS(obj%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol, "option after: rhs_f")
END BLOCK

! Test 4: DEALLOCATE resets the option to the default, interpolate
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%AlphaMethod(alpha=0.5_DFP)
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "DEALLOCATE: interpolate")
  CALL obj%Initiate(dt=dt)
  CALL OK(ABS(obj%rhs_f1 - 0.5_DFP) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 0.5_DFP) .LT. tol, "DEALLOCATE: rhs_f")
END BLOCK

END PROGRAM main
