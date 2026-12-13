!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Scalar minus a 1D polynomial
!
! c - p negates every coefficient of p and adds c to the constant term.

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

! Test 1: with a constant term, 5.0 - (1 + 2x) = 4 - 2x
BLOCK
  TYPE(Polynomial1D_) :: p, ans

  p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP], degree=[0_I4B, 1_I4B], &
                   varname="x")
  ans = 5.0_DFP - p
  CALL OK(ALL(ABS(ans%GetCoeff() - [4.0_DFP, -2.0_DFP]) .LT. tol), &
          "5.0 - (1 + 2x) = 4 - 2x")
END BLOCK

! Test 2: without a constant term, 5 - 3x^2, checked at x = 1
BLOCK
  TYPE(Polynomial1D_) :: p, ans

  p = Polynomial1D(coeff=[3.0_DFP], degree=[2_I4B], varname="x")
  ans = 5_I4B - p
  CALL OK(ABS(ans%Eval(1.0_DFP) - 2.0_DFP) .LT. tol, &
          "5 - 3x^2 at 1 is 2")
END BLOCK

END PROGRAM main
