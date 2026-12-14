!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monic recurrence coefficient beta_n of T_n
!
! GetBeta(n) returns beta_n of the monic recurrence:
! beta_0 = pi, beta_1 = 1/2 and beta_n = 1/4 for n >= 2.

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
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: beta for orders 0, 1 and 3
BLOCK
  CALL OK(ABS(obj%GetBeta(n=0_I4B) - pi) .LT. tol, "beta_0 = pi")
  CALL OK(ABS(obj%GetBeta(n=1_I4B) - 0.5_DFP) .LT. tol, "beta_1 = 1/2")
  CALL OK(ABS(obj%GetBeta(n=3_I4B) - 0.25_DFP) .LT. tol, "beta_3 = 1/4")
END BLOCK

END PROGRAM main
