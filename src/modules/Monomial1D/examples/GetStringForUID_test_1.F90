!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: String from which the uid of a 1D monomial is made
!
! GetStringForUID returns "varname^degree", for example "x^2".
! Initiate turns this string into the uid.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: x^2 and t^0
BLOCK
  TYPE(Monomial1D_) :: obj
  TYPE(String) :: astr

  obj = Monomial1D(degree=2_I4B, varname="x")
  astr = obj%GetStringForUID()
  CALL OK(astr%chars() .EQ. "x^2", "string is x^2")

  obj = Monomial1D(degree=0_I4B, varname="t")
  astr = obj%GetStringForUID()
  CALL OK(astr%chars() .EQ. "t^0", "string is t^0")
END BLOCK

END PROGRAM main
