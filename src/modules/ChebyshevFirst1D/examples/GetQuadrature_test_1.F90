!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Quadrature points and weights from the Chebyshev space
!
! GetQuadrature(n, quadType) returns n points in ans(:,1) and their
! weights in ans(:,2). The weights include 1/sqrt(1 - x^2), so they
! sum to pi.
!
! - Gauss, n = 3: zeros of T_3, weights pi/3.
! - GaussLobatto, n = 3: -1, 0, 1 with weights pi/4, pi/2, pi/4.
! - GaussRadauLeft, n = 3: -1, -cos(2pi/5), -cos(4pi/5) with weights
!   pi/5, 2pi/5, 2pi/5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: GaussRadauLeft
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 3
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: Gauss
BLOCK
  REAL(DFP) :: q(n, 2), r
  r = SQRT(3.0_DFP) / 2.0_DFP
  q = obj%GetQuadrature(n=n, quadType=Gauss)
  CALL OK(ALL(ABS(q(:, 1) - [-r, 0.0_DFP, r]) .LT. tol), "Gauss: points")
  CALL OK(ALL(ABS(q(:, 2) - pi / 3.0_DFP) .LT. tol), "Gauss: weights")
END BLOCK

! Test 2: Gauss-Lobatto
BLOCK
  REAL(DFP) :: q(n, 2)
  q = obj%GetQuadrature(n=n, quadType=GaussLobatto)
  CALL OK(ALL(ABS(q(:, 1) - [-1.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
          "GaussLobatto: points")
  CALL OK(ALL(ABS(q(:, 2) - pi * [0.25_DFP, 0.5_DFP, 0.25_DFP]) &
              .LT. tol), "GaussLobatto: weights")
END BLOCK

! Test 3: Gauss-Radau with the left end point
BLOCK
  REAL(DFP) :: q(n, 2), xs(n), ws(n)
  xs = [-1.0_DFP, -COS(0.4_DFP * pi), -COS(0.8_DFP * pi)]
  ws = pi * [0.2_DFP, 0.4_DFP, 0.4_DFP]
  q = obj%GetQuadrature(n=n, quadType=GaussRadauLeft)
  CALL OK(ALL(ABS(q(:, 1) - xs) .LT. tol), "GaussRadauLeft: points")
  CALL OK(ALL(ABS(q(:, 2) - ws) .LT. tol), "GaussRadauLeft: weights")
END BLOCK

END PROGRAM main
