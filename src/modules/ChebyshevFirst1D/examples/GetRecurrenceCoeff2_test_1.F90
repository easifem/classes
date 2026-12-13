!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Standard recurrence coefficients of T_n
!
! GetRecurrenceCoeff2(n) returns a, b and c of
! T_{k+1} = (a_k x + b_k) T_k - c_k T_{k-1}, k = 0, ..., n-1.
! For Chebyshev polynomials a = 1, 2, 2, ..., b = 0 and c = 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 3
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: a, b and c
BLOCK
  REAL(DFP) :: ans(0:n - 1, 3)
  ans = obj%GetRecurrenceCoeff2(n=n)
  CALL OK(ALL(ABS(ans(:, 1) - [1.0_DFP, 2.0_DFP, 2.0_DFP]) .LT. tol), &
          "a = 1, 2, 2")
  CALL OK(ALL(ABS(ans(:, 2)) .LT. tol), "b = 0")
  CALL OK(ALL(ABS(ans(:, 3) - 1.0_DFP) .LT. tol), "c = 1")
END BLOCK

END PROGRAM main
