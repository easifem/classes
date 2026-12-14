!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Recurrence coefficients of the monic Chebyshev polynomials
!
! ChebyshevFirst1D_%GetRecurrenceCoeff(n) returns rows 0 to n-1.
! Column 1 holds alpha, which is 0.
! Column 2 holds beta: pi, 1/2, 1/4, 1/4, ...

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 4
TYPE(ChebyshevFirst1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: alpha is zero
BLOCK
  REAL(DFP) :: ans(0:n - 1, 2)
  ans = obj%GetRecurrenceCoeff(n=n)
  CALL OK(ALL(ABS(ans(:, 1)) .LT. tol), "alpha = 0")
END BLOCK

! Test 2: beta values
BLOCK
  REAL(DFP) :: ans(0:n - 1, 2), expected(0:n - 1)
  expected = [pi, 0.5_DFP, 0.25_DFP, 0.25_DFP]
  ans = obj%GetRecurrenceCoeff(n=n)
  CALL OK(ALL(ABS(ans(:, 2) - expected) .LT. tol), &
          "beta = pi, 1/2, 1/4, 1/4")
END BLOCK

END PROGRAM main
