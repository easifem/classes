!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the display string of a 3D monomial
!
! GetDisplayString writes each variable with a nonzero power as
! "name^power", separated by one space. Variables with power 0 are
! left out.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: all powers nonzero
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: astr
  obj = Monomial3D(n1=2, n2=1, n3=3, varname1="x", varname2="y", &
                   varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(astr .EQ. "x^2 y^1 z^3", "x^2 y^1 z^3")
END BLOCK

! Test 2: a zero power in the middle is left out
BLOCK
  TYPE(Monomial3D_) :: obj
  TYPE(String) :: astr
  obj = Monomial3D(n1=1, n2=0, n3=2, varname1="x", varname2="y", &
                   varname3="z")
  astr = obj%GetDisplayString()
  CALL OK(astr .EQ. "x^1 z^2", "x^1 z^2")
END BLOCK

END PROGRAM main
