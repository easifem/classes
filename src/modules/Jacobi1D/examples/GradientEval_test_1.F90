!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GradientEval method of JacobiSpace1D class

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

! Legendre space: P3' = (15x^2 - 3)/2
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: one point (Orthopol_GradientEval1)
BLOCK
  REAL(DFP) :: ans
  ans = obj%GradientEval(n=3_I4B, x=0.5_DFP)
  CALL OK(ABS(ans - 0.375_DFP) .LT. tol, "GradientEval: P3'(0.5)")
END BLOCK

! Test 2: several points (Orthopol_GradientEval2)
! P3'(0) = -1.5, P3'(1) = 6
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%GradientEval(n=3_I4B, x=[0.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - [-1.5_DFP, 6.0_DFP]) .LT. tol), &
          "GradientEval: P3'(0) = -1.5, P3'(1) = 6")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
