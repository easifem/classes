!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Identifier string of a 2D polynomial
!
! GetStringForUID joins the strings of the terms with "+", in the order
! of the terms. Each term gives "<coeff>*<x>^<n1>*<y>^<n2>", where the
! coefficient has 17 significant digits.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + 2x y^3
BLOCK
  TYPE(Polynomial2D_) :: obj
  TYPE(String) :: astr
  INTEGER(I4B) :: degree(2, 2)
  degree(:, 1) = [0, 1]
  degree(:, 2) = [0, 3]
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  astr = obj%GetStringForUID()
  CALL OK(astr%chars() .EQ. "1.0000000000000000E+000*x^0*y^0"// &
          "+2.0000000000000000E+000*x^1*y^3", "1 + 2 x y^3")
END BLOCK

! Test 2: empty polynomial
BLOCK
  TYPE(Polynomial2D_) :: obj
  TYPE(String) :: astr
  astr = obj%GetStringForUID()
  CALL OK(LEN_TRIM(astr%chars()) .EQ. 0, "empty")
END BLOCK

END PROGRAM main
