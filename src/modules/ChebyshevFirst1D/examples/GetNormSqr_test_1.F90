!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Squared weighted norm of T_n
!
! GetNormSqr(n) returns the integral of T_n^2 / sqrt(1 - x^2)
! over [-1, 1]. It is pi for n = 0 and pi/2 for n >= 1.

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

! Test 1: orders 0 and 2
BLOCK
  CALL OK(ABS(obj%GetNormSqr(n=0_I4B) - pi) .LT. tol, "h_0 = pi")
  CALL OK(ABS(obj%GetNormSqr(n=2_I4B) - pi / 2.0_DFP) .LT. tol, &
          "h_2 = pi/2")
END BLOCK

END PROGRAM main
