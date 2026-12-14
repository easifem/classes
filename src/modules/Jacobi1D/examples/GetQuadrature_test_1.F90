!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetQuadrature method of JacobiSpace1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: GaussRadauLeft
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JacobiSpace1D_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Legendre space
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: 2-point Gauss rule, points +-1/sqrt(3), weights 1
BLOCK
  REAL(DFP) :: ans(2, 2), r
  r = 1.0_DFP / SQRT(3.0_DFP)
  ans = obj%GetQuadrature(n=2_I4B, quadType=Gauss)
  CALL OK(ALL(ABS(ans(:, 1) - [-r, r]) .LT. tol), &
          "GetQuadrature: Gauss points")
  CALL OK(ALL(ABS(ans(:, 2) - 1.0_DFP) .LT. tol), &
          "GetQuadrature: Gauss weights")
END BLOCK

! Test 2: 3-point Gauss-Lobatto rule, points -1, 0, 1
! weights 1/3, 4/3, 1/3
BLOCK
  REAL(DFP) :: ans(3, 2), w(3)
  w = [1.0_DFP, 4.0_DFP, 1.0_DFP] / 3.0_DFP
  ans = obj%GetQuadrature(n=3_I4B, quadType=GaussLobatto)
  CALL OK(ALL(ABS(ans(:, 1) - [-1.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
          "GetQuadrature: GaussLobatto points")
  CALL OK(ALL(ABS(ans(:, 2) - w) .LT. tol), &
          "GetQuadrature: GaussLobatto weights")
END BLOCK

! Test 3: 2-point left Radau rule, points -1, 1/3, weights 1/2, 3/2
BLOCK
  REAL(DFP) :: ans(2, 2)
  ans = obj%GetQuadrature(n=2_I4B, quadType=GaussRadauLeft)
  CALL OK(ALL(ABS(ans(:, 1) - [-1.0_DFP, 1.0_DFP / 3.0_DFP]) .LT. tol), &
          "GetQuadrature: GaussRadauLeft points")
  CALL OK(ALL(ABS(ans(:, 2) - [0.5_DFP, 1.5_DFP]) .LT. tol), &
          "GetQuadrature: GaussRadauLeft weights")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
