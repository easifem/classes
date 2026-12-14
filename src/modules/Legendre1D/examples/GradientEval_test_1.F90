!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivative of the Legendre polynomial of degree n
!
! GradientEval(n, x) returns P_n' at one point or at several points.
! P_3'(x) = (15x**2 - 3)/2, so P_3'(0.5) = 0.375 and P_3'(+-1) = 6.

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
  CALL OK(ABS(obj%GradientEval(n=3_I4B, x=0.5_DFP) - 0.375_DFP) &
          .LT. tol, "P3' at x = 0.5")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(3), expected(3)

  expected = [6.0_DFP, 0.375_DFP, 6.0_DFP]
  ans = obj%GradientEval(n=3_I4B, x=[-1.0_DFP, 0.5_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "P3' at three points")
END BLOCK

END PROGRAM main
