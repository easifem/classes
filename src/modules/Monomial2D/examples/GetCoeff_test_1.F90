!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Coefficient of a 2D monomial
!
! A Monomial2D_ has no coefficient of its own: GetCoeff always
! returns 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the coefficient is 1
BLOCK
  TYPE(Monomial2D_) :: obj
  CALL obj%Initiate(n1=3, n2=2, varname1="x", varname2="y")
  CALL OK(ABS(obj%GetCoeff() - 1.0_DFP) .LT. tol, "coefficient is 1")
END BLOCK

END PROGRAM main
