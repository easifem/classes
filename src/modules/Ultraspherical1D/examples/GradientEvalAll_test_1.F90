!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivatives of degrees 0 to n with GradientEvalAll
!
! GradientEvalAll(n, x) returns the first derivatives of the
! polynomials of degree 0 to n. It accepts one point or an array of
! points. For lambda = 1 the derivatives are 0, 2, 8x and 24x^2 - 4.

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
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: one point, derivatives at x = 0.5
BLOCK
  REAL(DFP) :: ans(4), expected(4)

  expected = [0.0_DFP, 2.0_DFP, 4.0_DFP, 2.0_DFP]
  ans = obj%GradientEvalAll(3_I4B, 0.5_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "dU(0:3) at 0.5")
END BLOCK

! Test 2: several points, row i holds the derivatives at x(i)
BLOCK
  REAL(DFP) :: ans(2, 4), expected(2, 4)

  expected(1, :) = [0.0_DFP, 2.0_DFP, 4.0_DFP, 2.0_DFP]
  expected(2, :) = [0.0_DFP, 2.0_DFP, -4.0_DFP, 2.0_DFP]
  ans = obj%GradientEvalAll(3_I4B, [0.5_DFP, -0.5_DFP])
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "dU(0:3) at two points")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
