!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: String that identifies the monomials of a 1D polynomial
!
! GetStringForUID joins the UID strings of the monomials, in order of
! increasing degree. The coefficients are not part of the string.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + 3x^2 gives "x^0x^2"
BLOCK
  TYPE(Polynomial1D_) :: p
  TYPE(String) :: astr

  p = Polynomial1D(coeff=[3.0_DFP, 1.0_DFP], degree=[2_I4B, 0_I4B], &
                   varname="x")
  astr = p%GetStringForUID()
  CALL OK(astr%chars() .EQ. "x^0x^2", "UID string is x^0x^2")
END BLOCK

! Test 2: the coefficients do not change the string
BLOCK
  TYPE(Polynomial1D_) :: p, q
  TYPE(String) :: a, b

  p = Polynomial1D(coeff=[1.0_DFP, 1.0_DFP], degree=[0_I4B, 2_I4B], &
                   varname="x")
  q = Polynomial1D(coeff=[7.0_DFP, -2.0_DFP], degree=[0_I4B, 2_I4B], &
                   varname="x")
  a = p%GetStringForUID()
  b = q%GetStringForUID()
  CALL OK(a%chars() .EQ. b%chars(), "same monomials, same string")
END BLOCK

END PROGRAM main
