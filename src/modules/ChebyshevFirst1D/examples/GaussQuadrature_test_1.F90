!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Gauss-Chebyshev quadrature points and weights
!
! GaussQuadrature returns an array of shape (n, 2) for T_n.
! Column 1 holds the zeros of T_n, column 2 the weights pi/n.
! The rule integrates f(x)/sqrt(1 - x^2) exactly for polynomials f
! of degree up to 2n - 1, e.g. the integral of x^2 is pi/2.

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
INTEGER(I4B), PARAMETER :: n = 3
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
CALL obj%Initiate(varname="x", n=n, coeff=coeff, scale=scale)

! Test 1: shape, points and weights
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: r
  r = SQRT(3.0_DFP) / 2.0_DFP
  q = obj%GaussQuadrature()
  CALL OK(SIZE(q, 1) .EQ. n .AND. SIZE(q, 2) .EQ. 2, "shape (3, 2)")
  CALL OK(ALL(ABS(q(:, 1) - [-r, 0.0_DFP, r]) .LT. tol), "points")
  CALL OK(ALL(ABS(q(:, 2) - pi / 3.0_DFP) .LT. tol), "weights pi/3")
END BLOCK

! Test 2: exactness, integral of x^2 w(x) is pi/2, of x^5 w(x) is 0
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  q = obj%GaussQuadrature()
  CALL OK(ABS(SUM(q(:, 2) * q(:, 1)**2) - pi / 2.0_DFP) .LT. tol, &
          "x^2 integrated exactly")
  CALL OK(ABS(SUM(q(:, 2) * q(:, 1)**5)) .LT. tol, &
          "x^5 integrated exactly")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
