!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monic recurrence coefficients from the Chebyshev space
!
! Chebyshev1Space1D_%GetRecurrenceCoeff(n) returns rows 0 to n-1.
! Column 1 holds alpha (0), column 2 holds beta (pi, 1/2, 1/4, ...).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 4
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: alpha and beta
BLOCK
  REAL(DFP) :: ans(0:n - 1, 2)
  ans = obj%GetRecurrenceCoeff(n=n)
  CALL OK(ALL(ABS(ans(:, 1)) .LT. tol), "alpha = 0")
  CALL OK(ALL(ABS(ans(:, 2) - [pi, 0.5_DFP, 0.25_DFP, 0.25_DFP]) &
              .LT. tol), "beta = pi, 1/2, 1/4, 1/4")
END BLOCK

END PROGRAM main
