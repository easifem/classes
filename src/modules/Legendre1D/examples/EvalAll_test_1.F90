!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate Legendre polynomials of degree 0 to n
!
! EvalAll(n, x) returns P_0(x), ..., P_n(x).
! For one point the result has n+1 entries.
! For several points it has shape (SIZE(x), n+1).
! At x = 0.5: P0 = 1, P1 = 0.5, P2 = -0.125, P3 = -0.4375.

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

  expected = [1.0_DFP, 0.5_DFP, -0.125_DFP, -0.4375_DFP]
  ans = obj%EvalAll(n=3_I4B, x=0.5_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "P0 to P3 at x = 0.5")
END BLOCK

! Test 2: several points, P_j(1) = 1 and P_j(-1) = (-1)**j
BLOCK
  REAL(DFP) :: ans(3, 4)

  ans = obj%EvalAll(n=3_I4B, x=[-1.0_DFP, 0.5_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans(1, :) - [1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP]) &
              .LT. tol), "row of x = -1")
  CALL OK(ALL(ABS(ans(2, :) - [1.0_DFP, 0.5_DFP, -0.125_DFP, &
                                -0.4375_DFP]) .LT. tol), "row of x = 0.5")
  CALL OK(ALL(ABS(ans(3, :) - 1.0_DFP) .LT. tol), "row of x = 1")
END BLOCK

END PROGRAM main
