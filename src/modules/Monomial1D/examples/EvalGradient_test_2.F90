!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Evaluate the derivative of a 1D monomial of negative degree
!
! EvalGradient(x) returns degree * x**(degree - 1), also for a negative
! degree. Then x must not be zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: d/dx x^-1 = -x^-2, which is -0.25 at x = 2
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=-1_I4B, varname="x")
  CALL OK(ABS(obj%Eval(2.0_DFP) - 0.5_DFP) .LT. tol, "x^-1 at 2 is 0.5")
  CALL OK(ABS(obj%EvalGradient(2.0_DFP) + 0.25_DFP) .LT. tol, &
          "d/dx x^-1 at 2 is -0.25")
END BLOCK

! Test 2: d/dx x^-2 = -2 x^-3, which is 2 at x = -1
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=-2_I4B, varname="x")
  CALL OK(ABS(obj%EvalGradient(-1.0_DFP) - 2.0_DFP) .LT. tol, &
          "d/dx x^-2 at -1 is 2")
END BLOCK

END PROGRAM main
