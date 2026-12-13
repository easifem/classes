!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Partial derivative of a 2D polynomial at a point
!
! EvalGradient(x, y, dim) returns dp/dx (dim = 1) or dp/dy (dim = 2)
! at the point (x, y).
!
! For p = 1 + 2x + 3x^2 y:
!
!   dp/dx = 2 + 6 x y
!   dp/dy = 3 x^2

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial2D_) :: obj
INTEGER(I4B) :: degree(3, 2)

CALL e%SetQuietMode(math%yes)

degree(:, 1) = [0, 1, 2]
degree(:, 2) = [0, 0, 1]
CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], degree=degree, &
                  varname1="x", varname2="y")

! Test 1: dp/dx at (2, 3) = 2 + 36 = 38
BLOCK
  REAL(DFP) :: ans
  ans = obj%EvalGradient(x=2.0_DFP, y=3.0_DFP, dim=1)
  CALL OK(ABS(ans - 38.0_DFP) .LT. tol, "dp/dx at (2, 3)")
END BLOCK

! Test 2: dp/dy at (2, 3) = 12
BLOCK
  REAL(DFP) :: ans
  ans = obj%EvalGradient(x=2.0_DFP, y=3.0_DFP, dim=2)
  CALL OK(ABS(ans - 12.0_DFP) .LT. tol, "dp/dy at (2, 3)")
END BLOCK

! Test 3: the result agrees with Grad followed by EvalScalar
BLOCK
  TYPE(Polynomial2D_) :: dp
  REAL(DFP) :: ans
  dp = obj%Grad(dim=1)
  ans = obj%EvalGradient(x=-1.0_DFP, y=0.5_DFP, dim=1)
  CALL OK(ABS(ans - dp%EvalScalar(x=-1.0_DFP, y=0.5_DFP)) .LT. tol, &
          "same as Grad then EvalScalar")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
