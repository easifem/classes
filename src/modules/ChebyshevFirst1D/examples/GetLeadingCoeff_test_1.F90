!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Leading coefficient of T_n
!
! GetLeadingCoeff(n) returns the coefficient of x^n in T_n.
! It is 1 for n = 0 and 2^(n-1) for n >= 1, e.g. T_3 = 4x^3 - 3x.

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
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: orders 0, 1 and 3
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeff(n=0_I4B) - 1.0_DFP) .LT. tol, "k_0 = 1")
  CALL OK(ABS(obj%GetLeadingCoeff(n=1_I4B) - 1.0_DFP) .LT. tol, "k_1 = 1")
  CALL OK(ABS(obj%GetLeadingCoeff(n=3_I4B) - 4.0_DFP) .LT. tol, "k_3 = 4")
END BLOCK

END PROGRAM main
