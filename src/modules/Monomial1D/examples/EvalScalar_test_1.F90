!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a 1D monomial at one point
!
! EvalScalar(x) returns x**degree. The generic Eval of
! AbstractFunction1D_ calls it.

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

! Test 1: x^3 at x = 2 and x = -1.5
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=3_I4B, varname="x")
  CALL OK(ABS(obj%EvalScalar(2.0_DFP) - 8.0_DFP) .LT. tol, &
          "x^3 at 2 is 8")
  CALL OK(ABS(obj%Eval(-1.5_DFP) + 3.375_DFP) .LT. tol, &
          "x^3 at -1.5 is -3.375")
END BLOCK

! Test 2: x^0 is 1 everywhere, also at x = 0
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=0_I4B, varname="x")
  CALL OK(ABS(obj%Eval(0.0_DFP) - 1.0_DFP) .LT. tol, "x^0 at 0 is 1")
  CALL OK(ABS(obj%Eval(7.0_DFP) - 1.0_DFP) .LT. tol, "x^0 at 7 is 1")
END BLOCK

END PROGRAM main
