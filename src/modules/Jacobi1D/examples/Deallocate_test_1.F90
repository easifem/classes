!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate method of JacobiSpace1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JacobiSpace1D_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

obj = JacobiSpace1D(alpha=1.0_DFP, beta=2.0_DFP)

! Test 1: Deallocate resets alpha and beta to zero
BLOCK
  REAL(DFP) :: param(2)
  CALL obj%DEALLOCATE()
  param = obj%GetParam()
  CALL OK(ALL(ABS(param) .LT. tol), "Deallocate: alpha = beta = 0")
END BLOCK

END PROGRAM main
