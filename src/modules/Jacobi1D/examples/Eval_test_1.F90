!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Eval method of JacobiSpace1D class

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

! Jacobi space with alpha = 1, beta = 0
! P1 = (3x + 1)/2, P2 = (5x^2 + 2x - 1)/2
obj = JacobiSpace1D(alpha=1.0_DFP, beta=0.0_DFP)

! Test 1: one point (Orthopol_Eval1)
BLOCK
  REAL(DFP) :: ans
  ans = obj%Eval(n=2_I4B, x=0.5_DFP)
  CALL OK(ABS(ans - 0.625_DFP) .LT. tol, "Eval: P2(0.5) = 0.625")
END BLOCK

! Test 2: several points (Orthopol_Eval2)
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%Eval(n=1_I4B, x=[-1.0_DFP, 1.0_DFP])
  CALL OK(ALL(ABS(ans - [-1.0_DFP, 2.0_DFP]) .LT. tol), &
          "Eval: P1(-1) = -1, P1(1) = 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
