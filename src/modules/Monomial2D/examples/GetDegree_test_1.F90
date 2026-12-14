!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Powers of a 2D monomial
!
! GetDegree returns [n1, n2], the powers of the first and the second
! variable.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: powers of x^4 y^1
BLOCK
  TYPE(Monomial2D_) :: obj
  INTEGER(I4B) :: degree(2)
  CALL obj%Initiate(n1=4, n2=1, varname1="x", varname2="y")
  degree = obj%GetDegree()
  CALL OK(degree(1) .EQ. 4, "n1 is 4")
  CALL OK(degree(2) .EQ. 1, "n2 is 1")
END BLOCK

! Test 2: an object that is not initiated gives [-1, -1]
BLOCK
  TYPE(Monomial2D_) :: obj
  CALL OK(ALL(obj%GetDegree() .EQ. [-1, -1]), "default is [-1, -1]")
END BLOCK

END PROGRAM main
