!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Readable string of a 2D polynomial
!
! GetDisplayString writes each term as its coefficient followed by the
! string of its monomial, for example "x^2 y^1". A positive coefficient
! gets a "+" sign. Terms with a zero coefficient are left out.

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

! Test 1: p = 1 + 2x - 3x^2 y + 0 x^3
BLOCK
  TYPE(Polynomial2D_) :: obj
  TYPE(String) :: astr
  CHARACTER(:), ALLOCATABLE :: s
  INTEGER(I4B) :: degree(4, 2)
  degree(:, 1) = [0, 1, 2, 3]
  degree(:, 2) = [0, 0, 1, 0]
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP, -3.0_DFP, 0.0_DFP], &
                    degree=degree, varname1="x", varname2="y")
  astr = obj%GetDisplayString()
  s = astr%chars()
  CALL OK(s(1:1) .EQ. "+", "starts with +")
  CALL OK(INDEX(s, "x^1") .GT. 0, "has x^1")
  CALL OK(INDEX(s, "-") .GT. 0, "negative coefficient")
  CALL OK(INDEX(s, "x^2 y^1") .GT. 0, "has x^2 y^1")
  CALL OK(INDEX(s, "x^3") .EQ. 0, "zero term left out")
END BLOCK

! Test 2: empty polynomial
BLOCK
  TYPE(Polynomial2D_) :: obj
  TYPE(String) :: astr
  astr = obj%GetDisplayString()
  CALL OK(LEN_TRIM(astr%chars()) .EQ. 0, "empty")
END BLOCK

END PROGRAM main
