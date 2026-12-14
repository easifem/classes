!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivatives of Legendre polynomials of degree 0 to n
!
! GradientEvalAll(n, x) returns P_0'(x), ..., P_n'(x).
! At x = 0.5: 0, 1, 1.5, 0.375.
! At x = 1: P_j'(1) = j(j+1)/2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LegendreSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = LegendreSpace1D()

! Test 1: one point
BLOCK
  REAL(DFP) :: ans(4), expected(4)

  expected = [0.0_DFP, 1.0_DFP, 1.5_DFP, 0.375_DFP]
  ans = obj%GradientEvalAll(n=3_I4B, x=0.5_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "P0' to P3' at x = 0.5")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(2, 4)

  ans = obj%GradientEvalAll(n=3_I4B, x=[-1.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans(1, :) - [0.0_DFP, 1.0_DFP, -3.0_DFP, 6.0_DFP]) &
              .LT. tol), "row of x = -1")
  CALL OK(ALL(ABS(ans(2, :) - [0.0_DFP, 1.0_DFP, 3.0_DFP, 6.0_DFP]) &
              .LT. tol), "row of x = 1")
END BLOCK

END PROGRAM main
