!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Degree of a 1D monomial
!
! GetDegree returns the power of the variable. A new Monomial1D_ that
! is not initiated has degree 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: degree of x^5
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=5_I4B, varname="x")
  CALL OK(obj%GetDegree() .EQ. 5_I4B, "degree is 5")
END BLOCK

! Test 2: default degree
BLOCK
  TYPE(Monomial1D_) :: obj

  CALL OK(obj%GetDegree() .EQ. 0_I4B, "default degree is 0")
END BLOCK

END PROGRAM main
