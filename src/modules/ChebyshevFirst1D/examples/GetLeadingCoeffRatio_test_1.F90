!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Ratio of leading coefficients of T_{n+1} and T_n
!
! GetLeadingCoeffRatio(n) returns k_{n+1} / k_n.
! It is 1 for n = 0 and 2 for n >= 1.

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

! Test 1: orders 0 and 2
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeffRatio(n=0_I4B) - 1.0_DFP) .LT. tol, &
          "k_1 / k_0 = 1")
  CALL OK(ABS(obj%GetLeadingCoeffRatio(n=2_I4B) - 2.0_DFP) .LT. tol, &
          "k_3 / k_2 = 2")
END BLOCK

END PROGRAM main
