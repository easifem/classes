!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a finite Legendre series
!
! EvalSum(n, x, coeff) returns sum_j coeff(j) P_j(x), j = 0 to n.
! With coeff = [1, 2, 0, 3] the series is 1 + 2 P1 + 3 P3.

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
REAL(DFP) :: coeff(0:3)

CALL e%SetQuietMode(math%yes)
obj = LegendreSpace1D()
coeff = [1.0_DFP, 2.0_DFP, 0.0_DFP, 3.0_DFP]

! Test 1: one point, 1 + 1 - 3 * 0.4375 = 0.6875
BLOCK
  CALL OK(ABS(obj%EvalSum(n=3_I4B, x=0.5_DFP, coeff=coeff) &
              - 0.6875_DFP) .LT. tol, "series at x = 0.5")
END BLOCK

! Test 2: several points, -4 at x = -1 and 6 at x = 1
BLOCK
  REAL(DFP) :: ans(2)

  ans = obj%EvalSum(n=3_I4B, x=[-1.0_DFP, 1.0_DFP], coeff=coeff)
  CALL OK(ALL(ABS(ans - [-4.0_DFP, 6.0_DFP]) .LT. tol), &
          "series at the end points")
END BLOCK

END PROGRAM main
