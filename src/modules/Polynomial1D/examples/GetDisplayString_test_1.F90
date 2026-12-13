!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Readable string of a 1D polynomial
!
! GetDisplayString writes each term as its coefficient followed by the
! monomial, for example x^2. Terms with a zero coefficient are left out.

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

! Test 1: p = 1 + 0x + 3x^2 shows x^0 and x^2, not x^1
BLOCK
  TYPE(Polynomial1D_) :: p
  TYPE(String) :: astr
  CHARACTER(:), ALLOCATABLE :: s

  p = Polynomial1D(coeff=[1.0_DFP, 0.0_DFP, 3.0_DFP], &
                   degree=[0_I4B, 1_I4B, 2_I4B], varname="x")
  astr = p%GetDisplayString()
  s = astr%chars()
  CALL OK(INDEX(s, "x^0") .GT. 0, "has the term x^0")
  CALL OK(INDEX(s, "x^2") .GT. 0, "has the term x^2")
  CALL OK(INDEX(s, "x^1") .EQ. 0, "zero term x^1 is left out")
END BLOCK

! Test 2: an empty polynomial gives an empty string
BLOCK
  TYPE(Polynomial1D_) :: p
  TYPE(String) :: astr

  astr = p%GetDisplayString()
  CALL OK(LEN_TRIM(astr%chars()) .EQ. 0, "empty string")
END BLOCK

END PROGRAM main
