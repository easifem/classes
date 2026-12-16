!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Derivative of 1D polynomials with negative degrees or no terms
!
! The derivative of x^(-1) is -x^(-2). The derivative of a polynomial
! without terms is the zero polynomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the derivative of x^(-1) is -x^(-2)
BLOCK
  TYPE(Polynomial1D_) :: p, dp

  p = Polynomial1D(coeff=[1.0_DFP], degree=[-1_I4B], varname="x")
  dp = p%Grad()
  CALL OK(ALL(dp%GetDegree() .EQ. [-2_I4B]), "degree [-2]")
  CALL OK(ALL(ABS(dp%GetCoeff() - [-1.0_DFP]) .LT. tol), &
          "coefficient [-1]")
END BLOCK

! Test 2: p = 2x^(-1) + 3 + x^2, Grad agrees with EvalGradient
BLOCK
  TYPE(Polynomial1D_) :: p, dp

  p = Polynomial1D(coeff=[2.0_DFP, 3.0_DFP, 1.0_DFP], &
                   degree=[-1_I4B, 0_I4B, 2_I4B], varname="x")
  dp = p%Grad()
  CALL OK(ABS(dp%Eval(2.0_DFP) - 3.5_DFP) .LT. tol, "p'(2) is 3.5")
  CALL OK(ABS(p%EvalGradient(2.0_DFP) - 3.5_DFP) .LT. tol, &
          "EvalGradient(2) is 3.5")
END BLOCK

! Test 3: the derivative of an empty polynomial is zero
BLOCK
  TYPE(Polynomial1D_) :: empty, dp

  dp = empty%Grad()
  CALL OK(ALL(dp%GetDegree() .EQ. [0_I4B]), "empty: degree [0]")
  CALL OK(ABS(dp%Eval(3.0_DFP)) .LT. tol, "empty: derivative is 0")
END BLOCK

END PROGRAM main
