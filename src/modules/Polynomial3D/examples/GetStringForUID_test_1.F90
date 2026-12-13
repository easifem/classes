!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the identifier string of a 3D polynomial
!
! GetStringForUID joins the identifier strings of the monomials of
! the polynomial, for example "x^1*y^0*z^0". It uses the powers and
! the variable names, not the coefficients.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: degree(1, 3)
TYPE(Polynomial3D_) :: f, g

CALL e%SetQuietMode(math%yes)

! f = 2 x
degree(1, :) = [1, 0, 0]
f = Polynomial3D(coeff=[2.0_DFP], degree=degree, varname1="x", &
                 varname2="y", varname3="z")

! Test 1: the string of a one-term polynomial
BLOCK
  TYPE(String) :: astr
  astr = f%GetStringForUID()
  CALL OK(astr%chars() .EQ. "x^1*y^0*z^0", "string of 2 x")
END BLOCK

! Test 2: polynomials with different powers have different strings
BLOCK
  TYPE(String) :: a, b
  degree(1, :) = [0, 1, 0]
  g = Polynomial3D(coeff=[2.0_DFP], degree=degree, varname1="x", &
                   varname2="y", varname3="z")
  a = f%GetStringForUID()
  b = g%GetStringForUID()
  CALL OK(a%chars() .NE. b%chars(), "2 x and 2 y differ")
END BLOCK

! Test 3: an empty polynomial has an empty string
BLOCK
  TYPE(Polynomial3D_) :: empty
  TYPE(String) :: astr
  astr = empty%GetStringForUID()
  CALL OK(LEN_TRIM(astr%chars()) .EQ. 0, "empty polynomial")
END BLOCK

CALL f%DEALLOCATE()
CALL g%DEALLOCATE()

END PROGRAM main
