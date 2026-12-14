!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivatives of a finite Legendre series
!
! GradientEvalSum(n, x, coeff) returns the first derivative of
! sum_j coeff(j) P_j(x). With the argument k it returns the k-th
! derivative. x is one point or several points.
! With coeff = [1, 2, 4, 3]:
! first derivative = 2 + 12x + 3 (15x**2 - 3)/2,
! second derivative = 12 + 45x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
TYPE(LegendreSpace1D_) :: obj
REAL(DFP) :: coeff(0:3)

CALL e%SetQuietMode(math%yes)
obj = LegendreSpace1D()
coeff = [1.0_DFP, 2.0_DFP, 4.0_DFP, 3.0_DFP]

! Test 1: first derivative at one point, 2 + 6 + 1.125 = 9.125
BLOCK
  CALL OK(ABS(obj%GradientEvalSum(n=3_I4B, x=0.5_DFP, coeff=coeff) &
              - 9.125_DFP) .LT. tol, "first derivative at x = 0.5")
END BLOCK

! Test 2: first derivative at several points, 8 at -1 and 32 at 1
BLOCK
  REAL(DFP) :: ans(2)

  ans = obj%GradientEvalSum(n=3_I4B, x=[-1.0_DFP, 1.0_DFP], &
                            coeff=coeff)
  CALL OK(ALL(ABS(ans - [8.0_DFP, 32.0_DFP]) .LT. tol), &
          "first derivative at the end points")
END BLOCK

! Test 3: second derivative at one point, 12 + 22.5 = 34.5
BLOCK
  CALL OK(ABS(obj%GradientEvalSum(n=3_I4B, x=0.5_DFP, coeff=coeff, &
                                  k=2_I4B) - 34.5_DFP) .LT. tol, &
          "second derivative at x = 0.5")
END BLOCK

! Test 4: second derivative at several points, -33 and 57
BLOCK
  REAL(DFP) :: ans(2)

  ans = obj%GradientEvalSum(n=3_I4B, x=[-1.0_DFP, 1.0_DFP], &
                            coeff=coeff, k=2_I4B)
  CALL OK(ALL(ABS(ans - [-33.0_DFP, 57.0_DFP]) .LT. tol), &
          "second derivative at the end points")
END BLOCK

END PROGRAM main
