!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ConvergenceInToInteger method of LinSolverOpt class
!
! ConvergenceInToInteger converts the quantity tested for convergence
! to its integer code. An unknown name gives the residual code.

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
  CALL OK(TypeLinSolverOpt%ConvergenceInToInteger("RESIDUAL") .EQ. &
          TypeConvergenceOpt%res, "RESIDUAL")
  CALL OK(TypeLinSolverOpt%ConvergenceInToInteger("sol") .EQ. &
          TypeConvergenceOpt%sol, "sol")
  CALL OK(TypeLinSolverOpt%ConvergenceInToInteger("RESIDUALSOL") .EQ. &
          TypeConvergenceOpt%both, "RESIDUALSOL")
  CALL OK(TypeLinSolverOpt%ConvergenceInToInteger("SOLRESIDUAL") .EQ. &
          TypeConvergenceOpt%both, "SOLRESIDUAL")
END BLOCK

! Test 2: unknown name gives the residual code
BLOCK
  CALL OK(TypeLinSolverOpt%ConvergenceInToInteger("xyz") .EQ. &
          TypeConvergenceOpt%res, "unknown name")
END BLOCK

END PROGRAM main
