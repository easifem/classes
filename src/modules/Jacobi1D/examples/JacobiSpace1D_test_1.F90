!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing the JacobiSpace1D constructor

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

! Test 1: the constructor stores alpha and beta
BLOCK
  REAL(DFP) :: param(2)
  param = obj%GetParam()
  CALL OK(ALL(ABS(param - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "JacobiSpace1D: alpha = 1, beta = 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
