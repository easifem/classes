!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Readable string of a 2D monomial
!
! GetDisplayString writes each variable with a nonzero power as
! "<varname>^<n>". The two parts are joined by a space. A variable
! with power 0 is left out.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: both powers nonzero
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(String) :: astr
  CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "x^2 y^3", "x^2 y^3")
END BLOCK

! Test 2: the second power is 0
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(String) :: astr
  CALL obj%Initiate(n1=4, n2=0, varname1="x", varname2="y")
  astr = obj%GetDisplayString()
  CALL OK(astr%chars() .EQ. "x^4", "x^4")
END BLOCK

END PROGRAM main
