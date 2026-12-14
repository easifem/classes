!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing EvalSum method of JacobiSpace1D class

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
REAL(DFP), PARAMETER :: coeff(0:2) = [1.0_DFP, 2.0_DFP, 3.0_DFP]

CALL e%SetQuietMode(math%yes)

! Legendre space; series f = P0 + 2 P1 + 3 P2
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: one point (Orthopol_EvalSum1)
! f(0.5) = 1 + 1 - 0.375 = 1.625
BLOCK
  REAL(DFP) :: ans
  ans = obj%EvalSum(n=2_I4B, x=0.5_DFP, coeff=coeff)
  CALL OK(ABS(ans - 1.625_DFP) .LT. tol, "EvalSum: f(0.5) = 1.625")
END BLOCK

! Test 2: several points (Orthopol_EvalSum2)
! f(1) = 1 + 2 + 3 = 6, f(-1) = 1 - 2 + 3 = 2
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%EvalSum(n=2_I4B, x=[1.0_DFP, -1.0_DFP], coeff=coeff)
  CALL OK(ALL(ABS(ans - [6.0_DFP, 2.0_DFP]) .LT. tol), &
          "EvalSum: f(1) = 6, f(-1) = 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
