!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ScaleToInteger method of LinSolverOpt class
!
! ScaleToInteger converts the name of a diagonal scaling to its
! integer code. An unknown name gives no scaling.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: known names
BLOCK
  CALL OK(TypeLinSolverOpt%ScaleToInteger("JACOBI") .EQ. &
          TypeLinSolverOpt%scale_jacobi, "JACOBI")
  CALL OK(TypeLinSolverOpt%ScaleToInteger("symdiag") .EQ. &
          TypeLinSolverOpt%scale_symm_diag, "symdiag")
  CALL OK(TypeLinSolverOpt%ScaleToInteger("NONE") .EQ. &
          TypeLinSolverOpt%scale_none, "NONE")
END BLOCK

! Test 2: unknown name gives no scaling
BLOCK
  CALL OK(TypeLinSolverOpt%ScaleToInteger("xyz") .EQ. &
          TypeLinSolverOpt%scale_none, "unknown name")
END BLOCK

END PROGRAM main
