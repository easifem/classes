!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate T_0 to T_n at one point or at several points
!
! EvalAll(n, x) returns T_0(x), ..., T_n(x).
! For a scalar x the result has n+1 entries.
! For an array x the result has SIZE(x) rows and n+1 columns.
! At x = 0.5: T_0..T_3 = 1, 0.5, -0.5, -1.
! At x = -1:  T_0..T_3 = 1, -1, 1, -1.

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

! Test 1: one point
BLOCK
  REAL(DFP) :: ans(n + 1)
  ans = obj%EvalAll(n=n, x=0.5_DFP)
  CALL OK(ALL(ABS(ans - [1.0_DFP, 0.5_DFP, -0.5_DFP, -1.0_DFP]) &
              .LT. tol), "T_0..T_3 at x = 0.5")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(2, n + 1)
  ans = obj%EvalAll(n=n, x=[0.5_DFP, -1.0_DFP])
  CALL OK(ALL(ABS(ans(1, :) - [1.0_DFP, 0.5_DFP, -0.5_DFP, -1.0_DFP]) &
              .LT. tol), "row 1: x = 0.5")
  CALL OK(ALL(ABS(ans(2, :) - [1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP]) &
              .LT. tol), "row 2: x = -1")
END BLOCK

END PROGRAM main
