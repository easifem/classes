!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monic recurrence coefficient alpha_n of T_n
!
! GetAlpha(n) returns alpha_n of the monic recurrence.
! Chebyshev polynomials are symmetric, so alpha_n = 0 for all n.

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

! Test 1: alpha is 0 for several orders
BLOCK
  CALL OK(ABS(obj%GetAlpha(n=0_I4B)) .LT. tol, "alpha_0 = 0")
  CALL OK(ABS(obj%GetAlpha(n=1_I4B)) .LT. tol, "alpha_1 = 0")
  CALL OK(ABS(obj%GetAlpha(n=5_I4B)) .LT. tol, "alpha_5 = 0")
END BLOCK

END PROGRAM main
