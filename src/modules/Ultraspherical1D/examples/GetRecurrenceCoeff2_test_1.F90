!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Standard recurrence coefficients with GetRecurrenceCoeff2
!
! GetRecurrenceCoeff2(n) returns a, b and c of
! p(j+1) = (a(j) x + b(j)) p(j) - c(j) p(j-1), for j = 0 to n-1.
! For lambda = 1 the recurrence is U(j+1) = 2 x U(j) - U(j-1), so
! a = 2, b = 0 and c = 1.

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

! Test 1: a, b and c for n = 4
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: ans(0:n - 1, 3)

  ans = obj%GetRecurrenceCoeff2(n)
  CALL OK(ALL(ABS(ans(:, 1) - 2.0_DFP) .LT. tol), "a is 2")
  CALL OK(ALL(ABS(ans(:, 2)) .LT. tol), "b is 0")
  CALL OK(ALL(ABS(ans(:, 3) - 1.0_DFP) .LT. tol), "c is 1")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
