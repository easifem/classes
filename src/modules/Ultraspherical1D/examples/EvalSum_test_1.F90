!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a finite series with EvalSum
!
! EvalSum(n, x, coeff) returns the sum of coeff(j) times the
! polynomial of degree j, for j = 0 to n. It accepts one point or an
! array of points. With lambda = 1 and coeff = [1, 2, 3], the sum is
! 1 + 2(2x) + 3(4x^2 - 1).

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
REAL(DFP), PARAMETER :: coeff(0:2) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: one point, the sum at x = 0.5 is 3
BLOCK
  CALL OK(ABS(obj%EvalSum(2_I4B, 0.5_DFP, coeff) - 3.0_DFP) .LT. tol, &
          "sum at 0.5")
END BLOCK

! Test 2: several points, the sum at 0.25 and 1 is -0.25 and 14
BLOCK
  REAL(DFP) :: ans(2), expected(2)

  expected = [-0.25_DFP, 14.0_DFP]
  ans = obj%EvalSum(2_I4B, [0.25_DFP, 1.0_DFP], coeff)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "sum at two points")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
