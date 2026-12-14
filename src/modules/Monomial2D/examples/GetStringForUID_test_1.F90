!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: String that identifies a 2D monomial
!
! GetStringForUID returns "<varname1>^<n1>*<varname2>^<n2>". Initiate
! hashes this string into the uid of the monomial. Powers equal to 0
! are written too.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Monomial2D_Class, ONLY: Monomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: x^2 y^3
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(String) :: astr
  CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")
  astr = obj%GetStringForUID()
  CALL OK(astr%chars() .EQ. "x^2*y^3", "x^2*y^3")
END BLOCK

! Test 2: zero powers are written
BLOCK
  TYPE(Monomial2D_) :: obj
  TYPE(String) :: astr
  CALL obj%Initiate(n1=0, n2=1, varname1="s", varname2="t")
  astr = obj%GetStringForUID()
  CALL OK(astr%chars() .EQ. "s^0*t^1", "s^0*t^1")
END BLOCK

END PROGRAM main
