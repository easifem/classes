!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Quadrature points and weights with GetQuadrature
!
! GetQuadrature(n, quadType) returns n points in column 1 and their
! weights in column 2. The weights include the weight function. For
! lambda = 1 the weight is sqrt(1-x^2), so the weights sum to pi/2 and
! the integral of x^2 sqrt(1-x^2) is pi/8.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: three Gauss points
BLOCK
  REAL(DFP) :: q(3, 2)

  q = obj%GetQuadrature(3_I4B, Gauss)
  CALL OK(ABS(SUM(q(:, 2)) - pi / 2.0_DFP) .LT. tol, "Gauss: sum w")
  CALL OK(ABS(SUM(q(:, 2) * q(:, 1)**2) - pi / 8.0_DFP) .LT. tol, &
          "Gauss: integral of x^2")
  CALL OK(ABS(SUM(q(:, 2) * q(:, 1)**4) - pi / 16.0_DFP) .LT. tol, &
          "Gauss: integral of x^4")
END BLOCK

! Test 2: four Gauss-Lobatto points include both end points
BLOCK
  REAL(DFP) :: q(4, 2)

  q = obj%GetQuadrature(4_I4B, GaussLobatto)
  CALL OK(ABS(q(1, 1) + 1.0_DFP) .LT. tol, "Lobatto: first is -1")
  CALL OK(ABS(q(4, 1) - 1.0_DFP) .LT. tol, "Lobatto: last is 1")
  CALL OK(ABS(SUM(q(:, 2)) - pi / 2.0_DFP) .LT. tol, "Lobatto: sum w")
  CALL OK(ABS(SUM(q(:, 2) * q(:, 1)**2) - pi / 8.0_DFP) .LT. tol, &
          "Lobatto: integral of x^2")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
