!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: GetOrder ignores terms with a zero coefficient
!
! Terms can cancel in a sum, a difference or a product. The polynomial
! keeps such a term with coefficient 0, but GetOrder does not count it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: x^2 - x^2 is the zero polynomial, its order is 0
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[1.0_DFP, -1.0_DFP], degree=[2_I4B, 2_I4B], &
                   varname="x")
  CALL OK(p%GetOrder() .EQ. 0_I4B, "x^2 - x^2 has order 0")
END BLOCK

! Test 2: the leading term cancels in (1 + x) - x
BLOCK
  TYPE(Polynomial1D_) :: p, q, ans

  p = Polynomial1D(coeff=[1.0_DFP, 1.0_DFP], degree=[0_I4B, 1_I4B], &
                   varname="x")
  q = Polynomial1D(coeff=[1.0_DFP], degree=[1_I4B], varname="x")
  ans = p - q
  CALL OK(ans%GetOrder() .EQ. 0_I4B, "(1 + x) - x has order 0")
END BLOCK

! Test 3: the order is the largest degree that is left
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP, 0.0_DFP], &
                   degree=[0_I4B, 3_I4B, 5_I4B], varname="x")
  CALL OK(p%GetOrder() .EQ. 3_I4B, "1 + 2x^3 + 0x^5 has order 3")
END BLOCK

! Test 4: a zero term below the leading term changes nothing
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[-1.0_DFP, 0.0_DFP, 1.0_DFP], &
                   degree=[0_I4B, 1_I4B, 2_I4B], varname="x")
  CALL OK(p%GetOrder() .EQ. 2_I4B, "-1 + 0x + x^2 has order 2")
END BLOCK

END PROGRAM main
