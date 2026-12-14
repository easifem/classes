!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Gauss-Lobatto-Chebyshev quadrature points and weights
!
! GaussLobattoQuadrature returns n+2 points and weights for T_n.
! With N = n + 1: x_j = -cos(pi j / N), j = 0, ..., N.
! The weights are pi/N, halved at both end points.
! For n = 2: points -1, -1/2, 1/2, 1 and weights
! pi/6, pi/3, pi/3, pi/6.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 2
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
CALL obj%Initiate(varname="x", n=n, coeff=coeff, scale=scale)

! Test 1: shape, points and weights
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  q = obj%GaussLobattoQuadrature()
  CALL OK(SIZE(q, 1) .EQ. n + 2 .AND. SIZE(q, 2) .EQ. 2, "shape (4, 2)")
  CALL OK(ALL(ABS(q(:, 1) - [-1.0_DFP, -0.5_DFP, 0.5_DFP, 1.0_DFP]) &
              .LT. tol), "points")
  CALL OK(ALL(ABS(q(:, 2) - pi * [1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP] &
                  / 6.0_DFP) .LT. tol), "weights")
END BLOCK

! Test 2: exactness, integral of x^4 w(x) is 3 pi / 8
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  q = obj%GaussLobattoQuadrature()
  CALL OK(ABS(SUM(q(:, 2)) - pi) .LT. tol, "weights sum to pi")
  CALL OK(ABS(SUM(q(:, 2) * q(:, 1)**4) - 3.0_DFP * pi / 8.0_DFP) &
          .LT. tol, "x^4 integrated exactly")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
