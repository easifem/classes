!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monic recurrence coefficients with GetRecurrenceCoeff
!
! GetRecurrenceCoeff(n) returns alpha in column 1 and beta in column 2,
! for the indices 0 to n-1. For lambda = 1 (Chebyshev polynomials of
! the second kind) alpha is 0, beta(0) is pi/2 and the other beta are
! 1/4.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: alpha and beta for n = 4
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: ans(0:n - 1, 2)

  ans = obj%GetRecurrenceCoeff(n)
  CALL OK(ALL(ABS(ans(:, 1)) .LT. tol), "alpha is zero")
  CALL OK(ABS(ans(0, 2) - pi / 2.0_DFP) .LT. tol, "beta(0) is pi/2")
  CALL OK(ALL(ABS(ans(1:, 2) - 0.25_DFP) .LT. tol), "beta(1:) is 1/4")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
