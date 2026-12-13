!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ConvergenceTypeToInteger method of LinSolverOpt class
!
! ConvergenceTypeToInteger converts the type of tolerance to its
! integer code. An unknown name gives the relative code.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: known names
BLOCK
  CALL OK(TypeLinSolverOpt%ConvergenceTypeToInteger("RELATIVE") .EQ. &
          TypeConvergenceOpt%relative, "RELATIVE")
  CALL OK(TypeLinSolverOpt%ConvergenceTypeToInteger("absolute") .EQ. &
          TypeConvergenceOpt%absolute, "absolute")
END BLOCK

! Test 2: unknown name gives the relative code
BLOCK
  CALL OK(TypeLinSolverOpt%ConvergenceTypeToInteger("xyz") .EQ. &
          TypeConvergenceOpt%relative, "unknown name")
END BLOCK

END PROGRAM main
