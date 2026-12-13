!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Legendre quadrature points and weights
!
! GetQuadrature(n, quadType) returns ans(n, 2): column 1 holds the
! points, column 2 the weights. The integral of x**4 over [-1, 1]
! is 2/5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LegendreSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = LegendreSpace1D()

! Test 1: Gauss rule with 3 points is exact for x**4
BLOCK
  REAL(DFP) :: ans(3, 2)

  ans = obj%GetQuadrature(n=3_I4B, quadType=qp%Gauss)
  CALL OK(ABS(SUM(ans(:, 2)) - 2.0_DFP) .LT. tol, "Gauss: weights sum 2")
  CALL OK(ABS(SUM(ans(:, 2) * ans(:, 1)**4) - 0.4_DFP) .LT. tol, &
          "Gauss: integral of x**4")
END BLOCK

! Test 2: Gauss-Lobatto rule with 4 points includes the end points
BLOCK
  REAL(DFP) :: ans(4, 2)

  ans = obj%GetQuadrature(n=4_I4B, quadType=qp%GaussLobatto)
  CALL OK(ABS(MINVAL(ans(:, 1)) + 1.0_DFP) .LT. tol, &
          "Lobatto: -1 is a point")
  CALL OK(ABS(MAXVAL(ans(:, 1)) - 1.0_DFP) .LT. tol, &
          "Lobatto: 1 is a point")
  CALL OK(ABS(SUM(ans(:, 2) * ans(:, 1)**4) - 0.4_DFP) .LT. tol, &
          "Lobatto: integral of x**4")
END BLOCK

END PROGRAM main
