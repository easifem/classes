!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Product of two 1D monomials
!
! The operator * returns the monomial whose degree is the sum of the
! two degrees: x^2 * x^3 = x^5. The result takes the variable name of
! the left operand.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: x^2 * x^3 = x^5
BLOCK
  TYPE(Monomial1D_) :: a, b, ans

  a = Monomial1D(degree=2_I4B, varname="x")
  b = Monomial1D(degree=3_I4B, varname="x")
  ans = a * b
  CALL OK(ans%GetDegree() .EQ. 5_I4B, "degree is 5")
  CALL OK(ans%varname%chars() .EQ. "x", "varname is x")
  CALL OK(ABS(ans%Eval(2.0_DFP) - 32.0_DFP) .LT. 1.0E-12_DFP, &
          "x^5 at 2 is 32")
END BLOCK

! Test 2: x^0 is the identity
BLOCK
  TYPE(Monomial1D_) :: a, one, ans

  a = Monomial1D(degree=4_I4B, varname="x")
  one = Monomial1D(degree=0_I4B, varname="x")
  ans = one * a
  CALL OK(ans%GetDegree() .EQ. 4_I4B, "x^0 * x^4 = x^4")
  CALL OK(ans%uid .EQ. a%uid, "uid equals that of x^4")
END BLOCK

END PROGRAM main
