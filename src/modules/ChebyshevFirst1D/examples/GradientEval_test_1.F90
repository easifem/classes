!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivative of T_n at one or several points
!
! GradientEval(n, x) returns T_n'(x).
! T_3'(x) = 12x^2 - 3, so T_3'(0.2) = -2.52, T_3'(0.5) = 0 and
! T_3'(1) = 9.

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

! Test 1: one point
BLOCK
  CALL OK(ABS(obj%GradientEval(n=3_I4B, x=0.2_DFP) + 2.52_DFP) .LT. tol, &
          "T_3'(0.2) = -2.52")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%GradientEval(n=3_I4B, x=[0.5_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - [0.0_DFP, 9.0_DFP]) .LT. tol), &
          "T_3'(0.5) = 0, T_3'(1) = 9")
END BLOCK

END PROGRAM main
