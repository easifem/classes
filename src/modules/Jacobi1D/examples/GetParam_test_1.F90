!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetParam method of JacobiSpace1D class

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

obj = JacobiSpace1D(alpha=-0.5_DFP, beta=3.0_DFP)

! Test 1: ans(1) is alpha and ans(2) is beta
BLOCK
  REAL(DFP) :: param(2)
  param = obj%GetParam()
  CALL OK(ABS(param(1) + 0.5_DFP) .LT. tol, "GetParam: alpha = -0.5")
  CALL OK(ABS(param(2) - 3.0_DFP) .LT. tol, "GetParam: beta = 3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
