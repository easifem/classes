!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Derivative of a 1D monomial as a polynomial
!
! The derivative of x^n is n x^(n-1). It has a coefficient, so a
! Monomial1D_ cannot hold it. Assign the monomial to a Polynomial1D_
! and call Grad, or use the operator .Grad.
!
! The result agrees with EvalGradient of the monomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x0 = 2.0_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: derivative of x^3 is 3 x^2
BLOCK
  TYPE(Monomial1D_) :: obj
  TYPE(Polynomial1D_) :: p, ans

  obj = Monomial1D(degree=3_I4B, varname="x")
  p = obj
  ans = p%Grad()
  CALL OK(ALL(ans%GetDegree() .EQ. [2]), "x^3: degree")
  CALL OK(ALL(ABS(ans%GetCoeff() - 3.0_DFP) .LT. tol), "x^3: coeff")
  CALL OK(ABS(ans%EvalScalar(x0) - 12.0_DFP) .LT. tol, "x^3: value")
  CALL OK(ABS(ans%EvalScalar(x0) - obj%EvalGradient(x0)) .LT. tol, &
          "x^3: agrees with EvalGradient")
END BLOCK

! Test 2: the operator .Grad. gives the same result
BLOCK
  TYPE(Monomial1D_) :: obj
  TYPE(Polynomial1D_) :: p, ans

  obj = Monomial1D(degree=2_I4B, varname="t")
  p = obj
  ans = .Grad.p
  CALL OK(ABS(ans%EvalScalar(x0) - obj%EvalGradient(x0)) .LT. tol, &
          ".Grad. t^2 agrees with EvalGradient")
END BLOCK

! Test 3: the derivative of the constant x^0 is 0
BLOCK
  TYPE(Monomial1D_) :: obj
  TYPE(Polynomial1D_) :: p, ans

  obj = Monomial1D(degree=0_I4B, varname="x")
  p = obj
  ans = p%Grad()
  CALL OK(ABS(ans%EvalScalar(x0)) .LT. tol, "x^0: zero")
  CALL OK(ABS(obj%EvalGradient(x0)) .LT. tol, "x^0: EvalGradient is zero")
END BLOCK

END PROGRAM main
