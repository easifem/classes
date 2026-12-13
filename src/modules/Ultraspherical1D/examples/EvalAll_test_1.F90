!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate degrees 0 to n at one point with EvalAll
!
! EvalAll(n, x) with a scalar x returns the values of the polynomials
! of degree 0 to n at x. For lambda = 1 the polynomials are
! U(0) = 1, U(1) = 2x, U(2) = 4x^2 - 1 and U(3) = 8x^3 - 4x.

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

! Test 1: degrees 0 to 3 at x = 0.5
BLOCK
  REAL(DFP) :: ans(4), expected(4)

  expected = [1.0_DFP, 1.0_DFP, 0.0_DFP, -1.0_DFP]
  ans = obj%EvalAll(3_I4B, 0.5_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "U(0:3) at 0.5")
END BLOCK

! Test 2: degree 0 only, at x = 0.3
BLOCK
  REAL(DFP) :: ans(1)

  ans = obj%EvalAll(0_I4B, 0.3_DFP)
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "U(0) = 1")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
