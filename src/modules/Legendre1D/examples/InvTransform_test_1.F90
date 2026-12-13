!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Inverse discrete Legendre transform
!
! InvTransform(n, coeff, x) returns sum_j coeff(j) P_j(x) at one point
! or at several points. With coeff = [1, 2, 0, 3] the value is
! 0.6875 at x = 0.5, -4 at x = -1 and 6 at x = 1.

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

! Test 1: one point
BLOCK
  CALL OK(ABS(obj%InvTransform(n=3_I4B, coeff=coeff, x=0.5_DFP) &
              - 0.6875_DFP) .LT. tol, "value at x = 0.5")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(2)

  ans = obj%InvTransform(n=3_I4B, coeff=coeff, x=[-1.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - [-4.0_DFP, 6.0_DFP]) .LT. tol), &
          "values at the end points")
END BLOCK

END PROGRAM main
