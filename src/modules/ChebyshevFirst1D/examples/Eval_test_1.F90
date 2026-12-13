!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate T_n at one point or at several points
!
! Eval(n, x) returns T_n(x). T_3(x) = 4x^3 - 3x, so T_3(0.5) = -1.
! T_n(cos(t)) = cos(n t) gives more exact values.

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
  CALL OK(ABS(obj%Eval(n=3_I4B, x=0.5_DFP) + 1.0_DFP) .LT. tol, &
          "T_3(0.5) = -1")
  CALL OK(ABS(obj%Eval(n=0_I4B, x=0.3_DFP) - 1.0_DFP) .LT. tol, &
          "T_0(0.3) = 1")
END BLOCK

! Test 2: several points, T_5(cos t) = cos(5 t)
BLOCK
  REAL(DFP) :: t(3), ans(3)
  t = [0.1_DFP, 0.7_DFP, 2.0_DFP]
  ans = obj%Eval(n=5_I4B, x=COS(t))
  CALL OK(ALL(ABS(ans - COS(5.0_DFP * t)) .LT. tol), &
          "T_5(cos t) = cos(5t)")
END BLOCK

END PROGRAM main
