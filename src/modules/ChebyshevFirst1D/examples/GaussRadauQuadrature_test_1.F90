!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Gauss-Radau-Chebyshev quadrature points and weights
!
! GaussRadauQuadrature(a) returns n+1 points and weights for T_n.
! The end point a (-1 or +1) is one of the points.
! For a = -1 and N = n:
!   x_j = -cos(2 pi j / (2N + 1)), j = 0, ..., N
!   w_0 = pi / (2N + 1), w_j = 2 pi / (2N + 1) for j >= 1.
! The weights sum to pi, the integral of 1/sqrt(1 - x^2).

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

! Test 1: a = -1, shape and points
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: expected(3)
  expected = [-1.0_DFP, -COS(0.4_DFP * pi), -COS(0.8_DFP * pi)]
  q = obj%GaussRadauQuadrature(a=-1.0_DFP)
  CALL OK(SIZE(q, 1) .EQ. n + 1 .AND. SIZE(q, 2) .EQ. 2, &
          "a=-1: shape (3, 2)")
  CALL OK(ALL(ABS(q(:, 1) - expected) .LT. tol), "a=-1: points")
END BLOCK

! Test 2: a = -1, weights
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: expected(3)
  expected = [pi / 5.0_DFP, 2.0_DFP * pi / 5.0_DFP, 2.0_DFP * pi / 5.0_DFP]
  q = obj%GaussRadauQuadrature(a=-1.0_DFP)
  CALL OK(ALL(ABS(q(:, 2) - expected) .LT. tol), "a=-1: weights")
  CALL OK(ABS(SUM(q(:, 2)) - pi) .LT. tol, "a=-1: weights sum to pi")
  CALL OK(ABS(SUM(q(:, 2) * q(:, 1)**2) - pi / 2.0_DFP) .LT. tol, &
          "a=-1: x^2 integrated exactly")
END BLOCK

! Test 3: a = +1 includes the right end point
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  q = obj%GaussRadauQuadrature(a=1.0_DFP)
  CALL OK(ANY(ABS(q(:, 1) - 1.0_DFP) .LT. tol), "a=+1: x = 1 is a point")
  CALL OK(ALL(ABS(q(:, 1) + 1.0_DFP) .GT. tol), &
          "a=+1: x = -1 is not a point")
  CALL OK(ABS(SUM(q(:, 2)) - pi) .LT. tol, "a=+1: weights sum to pi")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
