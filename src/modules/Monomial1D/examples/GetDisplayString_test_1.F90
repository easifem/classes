!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display string of a 1D monomial
!
! GetDisplayString returns "varname^degree", for example "y^3".
! Display writes this string.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Monomial1D_) :: obj
TYPE(String) :: astr

CALL e%SetQuietMode(math%yes)

obj = Monomial1D(degree=3_I4B, varname="y")

! Test 1: the string of y^3
astr = obj%GetDisplayString()
CALL OK(astr%chars() .EQ. "y^3", "string is y^3")

END PROGRAM main
