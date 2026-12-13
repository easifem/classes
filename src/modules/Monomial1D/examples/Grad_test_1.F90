!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monomial of the derivative of a 1D monomial
!
! Grad (and the operator .Grad.) returns the monomial x^(n-1) for
! x^n with n > 0, and x^0 for n = 0. It drops the factor n, because a
! Monomial1D_ has no coefficient. Use EvalGradient for the value of
! the derivative.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Grad of x^3 is x^2
BLOCK
  TYPE(Monomial1D_) :: obj, ans

  obj = Monomial1D(degree=3_I4B, varname="x")
  ans = obj%Grad()
  CALL OK(ans%GetDegree() .EQ. 2_I4B, "degree is 2")
  CALL OK(ans%varname%chars() .EQ. "x", "varname is kept")
END BLOCK

! Test 2: the operator .Grad. gives the same result
BLOCK
  TYPE(Monomial1D_) :: obj, ans

  obj = Monomial1D(degree=1_I4B, varname="t")
  ans = .Grad.obj
  CALL OK(ans%GetDegree() .EQ. 0_I4B, ".Grad. t is t^0")
  CALL OK(ans%varname%chars() .EQ. "t", ".Grad. keeps varname")
END BLOCK

! Test 3: Grad of x^0 is x^0
BLOCK
  TYPE(Monomial1D_) :: obj, ans

  obj = Monomial1D(degree=0_I4B, varname="x")
  ans = obj%Grad()
  CALL OK(ans%GetDegree() .EQ. 0_I4B, "Grad x^0 has degree 0")
END BLOCK

END PROGRAM main
