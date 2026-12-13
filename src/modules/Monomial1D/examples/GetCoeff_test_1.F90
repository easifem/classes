!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Coefficient of a 1D monomial
!
! GetCoeff returns 1.0. A Monomial1D_ has no coefficient of its own.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial1D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial1D(degree=4_I4B, varname="x")

! Test 1: the coefficient is exactly 1
CALL OK(obj%GetCoeff() .EQ. 1.0_DFP, "coefficient is 1")

END PROGRAM main
