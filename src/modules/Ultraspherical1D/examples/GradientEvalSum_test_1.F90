!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivative of a finite series with GradientEvalSum
!
! GradientEvalSum(n, x, coeff) returns the first derivative of the sum
! of coeff(j) times the polynomial of degree j. With the extra
! argument k it returns the kth derivative. Each form accepts one point
! or an array of points.
!
! For lambda = 1: U(1)' = 2, U(2)' = 8x, U(2)'' = 8 and U(3)'' = 48x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: c2(0:2) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: c3(0:3) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: first derivative at one point, 2*2 + 3*8*0.5 = 16
BLOCK
  REAL(DFP) :: ans

  ans = obj%GradientEvalSum(2_I4B, 0.5_DFP, c2)
  CALL OK(ABS(ans - 16.0_DFP) .LT. tol, "first derivative at 0.5")
END BLOCK

! Test 2: first derivative at x = 0.5 and x = 0
BLOCK
  REAL(DFP) :: ans(2), expected(2)

  expected = [16.0_DFP, 4.0_DFP]
  ans = obj%GradientEvalSum(2_I4B, [0.5_DFP, 0.0_DFP], c2)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "first derivative, array")
END BLOCK

! Test 3: second derivative at one point, 3*8 + 4*48*0.5 = 120
BLOCK
  REAL(DFP) :: ans

  ans = obj%GradientEvalSum(3_I4B, 0.5_DFP, c3, 2_I4B)
  CALL OK(ABS(ans - 120.0_DFP) .LT. tol, "second derivative at 0.5")
END BLOCK

! Test 4: second derivative at x = 0.5 and x = 0
BLOCK
  REAL(DFP) :: ans(2), expected(2)

  expected = [120.0_DFP, 24.0_DFP]
  ans = obj%GradientEvalSum(3_I4B, [0.5_DFP, 0.0_DFP], c3, 2_I4B)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "second derivative, array")
END BLOCK

! Test 5: k = 0 gives the series itself, 1 + 2 + 0 - 4 = -1
BLOCK
  REAL(DFP) :: ans

  ans = obj%GradientEvalSum(3_I4B, 0.5_DFP, c3, 0_I4B)
  CALL OK(ABS(ans + 1.0_DFP) .LT. tol, "k = 0 gives the series")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
