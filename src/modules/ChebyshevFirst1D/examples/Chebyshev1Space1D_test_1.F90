!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build the space of Chebyshev polynomials of the first kind
!
! Chebyshev1Space1D returns the space as a value.
! The space evaluates T_n for any order n, e.g. T_2(0.5) = -0.5.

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

! Test 1: evaluate T_2 and T_3 at x = 0.5
BLOCK
  CALL OK(ABS(obj%Eval(n=2_I4B, x=0.5_DFP) + 0.5_DFP) .LT. tol, &
          "T_2(0.5) = -0.5")
  CALL OK(ABS(obj%Eval(n=3_I4B, x=0.5_DFP) + 1.0_DFP) .LT. tol, &
          "T_3(0.5) = -1")
END BLOCK

! Test 2: T_n(1) = 1 and T_n(-1) = (-1)^n
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%Eval(n=3_I4B, x=[-1.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - [-1.0_DFP, 1.0_DFP]) .LT. tol), &
          "T_3(-1) = -1, T_3(1) = 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
