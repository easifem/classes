!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GradientEvalSum method of JacobiSpace1D class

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

! Legendre space; f = P0 + 2 P1 + 3 P2, f' = 2 + 9x, f'' = 9
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: first derivative at one point (Orthopol_GradientEvalSum1)
BLOCK
  REAL(DFP) :: ans
  ans = obj%GradientEvalSum(n=2_I4B, x=0.5_DFP, coeff=coeff)
  CALL OK(ABS(ans - 6.5_DFP) .LT. tol, "GradientEvalSum: f'(0.5) = 6.5")
END BLOCK

! Test 2: first derivative at several points (Orthopol_GradientEvalSum2)
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%GradientEvalSum(n=2_I4B, x=[0.0_DFP, 1.0_DFP], coeff=coeff)
  CALL OK(ALL(ABS(ans - [2.0_DFP, 11.0_DFP]) .LT. tol), &
          "GradientEvalSum: f'(0) = 2, f'(1) = 11")
END BLOCK

! Test 3: second derivative at one point (Orthopol_GradientEvalSum3)
BLOCK
  REAL(DFP) :: ans
  ans = obj%GradientEvalSum(n=2_I4B, x=0.5_DFP, coeff=coeff, k=2_I4B)
  CALL OK(ABS(ans - 9.0_DFP) .LT. tol, "GradientEvalSum: f''(0.5) = 9")
END BLOCK

! Test 4: second derivative at several points (Orthopol_GradientEvalSum4)
BLOCK
  REAL(DFP) :: ans(2)
  ans = obj%GradientEvalSum(n=2_I4B, x=[-1.0_DFP, 1.0_DFP], &
                            coeff=coeff, k=2_I4B)
  CALL OK(ALL(ABS(ans - 9.0_DFP) .LT. tol), &
          "GradientEvalSum: f''(-1) = f''(1) = 9")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
