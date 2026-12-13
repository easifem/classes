!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate one polynomial with Eval
!
! Eval(n, x) returns the value of the polynomial of degree n. It
! accepts one point or an array of points. For lambda = 1,
! U(3) = 8x^3 - 4x.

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

! Test 1: one point, U(3)(0.5) = -1 and U(2)(0.5) = 0
BLOCK
  CALL OK(ABS(obj%Eval(3_I4B, 0.5_DFP) + 1.0_DFP) .LT. tol, &
          "U(3)(0.5) = -1")
  CALL OK(ABS(obj%Eval(2_I4B, 0.5_DFP)) .LT. tol, "U(2)(0.5) = 0")
END BLOCK

! Test 2: several points, U(3) at -0.5, 0 and 1
BLOCK
  REAL(DFP) :: ans(3), expected(3)

  expected = [1.0_DFP, 0.0_DFP, 4.0_DFP]
  ans = obj%Eval(3_I4B, [-0.5_DFP, 0.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "U(3) at three points")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
