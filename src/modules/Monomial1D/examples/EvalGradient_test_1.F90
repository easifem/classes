!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate the derivative of a 1D monomial
!
! EvalGradient(x) returns degree * x**(degree - 1). For degree 0 it
! returns 0.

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

! Test 1: d/dx x^3 = 3 x^2, which is 12 at x = 2
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=3_I4B, varname="x")
  CALL OK(ABS(obj%EvalGradient(2.0_DFP) - 12.0_DFP) .LT. tol, &
          "d/dx x^3 at 2 is 12")
END BLOCK

! Test 2: d/dx x = 1, also at x = 0
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=1_I4B, varname="x")
  CALL OK(ABS(obj%EvalGradient(0.0_DFP) - 1.0_DFP) .LT. tol, &
          "d/dx x at 0 is 1")
END BLOCK

! Test 3: the derivative of x^0 is 0
BLOCK
  TYPE(Monomial1D_) :: obj

  obj = Monomial1D(degree=0_I4B, varname="x")
  CALL OK(ABS(obj%EvalGradient(5.0_DFP)) .LT. tol, "d/dx x^0 is 0")
END BLOCK

END PROGRAM main
