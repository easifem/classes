!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a 1D monomial at several points
!
! EvalVector(x) returns x(i)**degree for each entry of x. The result
! has the size of x.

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
TYPE(Monomial1D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = Monomial1D(degree=2_I4B, varname="x")

! Test 1: x^2 at -1, 0, 1, 3
BLOCK
  REAL(DFP) :: x(4), ans(4)

  x = [-1.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP]
  ans = obj%EvalVector(x)
  CALL OK(ALL(ABS(ans - [1.0_DFP, 0.0_DFP, 1.0_DFP, 9.0_DFP]) .LT. tol), &
          "x^2 at -1, 0, 1, 3")
END BLOCK

! Test 2: an empty x gives an empty result
BLOCK
  REAL(DFP) :: x(0)

  CALL OK(SIZE(obj%EvalVector(x)) .EQ. 0_I4B, "empty input")
END BLOCK

END PROGRAM main
