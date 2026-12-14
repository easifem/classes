!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GradientEvalAll method of JacobiSpace1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JacobiSpace1D_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Legendre space: P0' = 0, P1' = 1, P2' = 3x, P3' = (15x^2 - 3)/2
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: one point (Orthopol_GradientEvalAll1)
BLOCK
  REAL(DFP) :: ans(4)
  ans = obj%GradientEvalAll(n=3_I4B, x=0.5_DFP)
  CALL OK(ALL(ABS(ans - [0.0_DFP, 1.0_DFP, 1.5_DFP, 0.375_DFP]) &
              .LT. tol), "GradientEvalAll: one point x = 0.5")
END BLOCK

! Test 2: several points (Orthopol_GradientEvalAll2)
! at x = 1, P_k'(1) = k(k+1)/2
BLOCK
  REAL(DFP) :: ans(2, 4)
  ans = obj%GradientEvalAll(n=3_I4B, x=[0.5_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans(1, :) - [0.0_DFP, 1.0_DFP, 1.5_DFP, 0.375_DFP]) &
              .LT. tol), "GradientEvalAll: several points, x = 0.5")
  CALL OK(ALL(ABS(ans(2, :) - [0.0_DFP, 1.0_DFP, 3.0_DFP, 6.0_DFP]) &
              .LT. tol), "GradientEvalAll: several points, x = 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
