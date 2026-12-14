!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetForceEvaluation and GetForceEvaluation of
! CSDAlgorithm2_
!
! With "interpolate" the force of substep k is
! (1 - forceTime(k)) F(tn) + forceTime(k) F(t(n+1)); with "evaluate" it
! is the force at the force time. The test uses Bathe method with
! splittingRatio = 0.6, so forceTime = (0.6, 1).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%BatheMethod(splittingRatio=0.6_DFP)

! Test 1: the default is interpolate
BLOCK
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "default is I")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ALL(ABS(obj%rhs_f1 - [0.4_DFP, 0.0_DFP]) .LT. tol), &
          "interpolate: rhs_f1 = 1 - forceTime")
  CALL OK(ALL(ABS(obj%rhs_f2 - [0.6_DFP, 1.0_DFP]) .LT. tol), &
          "interpolate: rhs_f2 = forceTime")
  CALL OK((.NOT. obj%rhs_f1_zero(1)) .AND. obj%rhs_f1_zero(2), &
          "interpolate: rhs_f1 of the last substep is zero")
END BLOCK

! Test 2: evaluate; only the first letter is used, case insensitive
BLOCK
  CALL obj%SetForceEvaluation("Evaluate")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", "GetForceEvaluation is E")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated after the change")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(ALL(ABS(obj%rhs_f1) .LT. tol), "evaluate: rhs_f1 = 0")
  CALL OK(ALL(ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol), "evaluate: rhs_f2 = 1")
END BLOCK

! Test 3: back to interpolate with a short lower case value
BLOCK
  CALL obj%SetForceEvaluation("i")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "SetForceEvaluation('i')")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
