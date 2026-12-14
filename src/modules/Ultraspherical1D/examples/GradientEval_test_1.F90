!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivative of one polynomial with GradientEval
!
! GradientEval(n, x) returns the first derivative of the polynomial of
! degree n. It accepts one point or an array of points. For lambda = 1
! the derivative of U(3) is 24x^2 - 4.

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

! Test 1: one point, dU(3)(0.5) = 2 and dU(0)(0.5) = 0
BLOCK
  CALL OK(ABS(obj%GradientEval(3_I4B, 0.5_DFP) - 2.0_DFP) .LT. tol, &
          "dU(3)(0.5) = 2")
  CALL OK(ABS(obj%GradientEval(0_I4B, 0.5_DFP)) .LT. tol, &
          "dU(0)(0.5) = 0")
END BLOCK

! Test 2: several points, dU(3) at 0 and 1 is -4 and 20
BLOCK
  REAL(DFP) :: ans(2), expected(2)

  expected = [-4.0_DFP, 20.0_DFP]
  ans = obj%GradientEval(3_I4B, [0.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "dU(3) at two points")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
