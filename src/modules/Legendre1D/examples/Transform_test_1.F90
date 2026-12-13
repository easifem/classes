!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Discrete Legendre transform
!
! Transform returns the Legendre coefficients of degree 0 to n.
! The first form takes function values at n+1 quadrature points and
! the weights. The second form takes a function f on [x1, x2].

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
TYPE(LegendreSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = LegendreSpace1D()

! Test 1: values of 1 + 2 P1 + 3 P3 at 4 Gauss points
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3
  REAL(DFP) :: quad(n + 1, 2), fval(0:n), ans(0:n), expected(0:n)

  expected = [1.0_DFP, 2.0_DFP, 0.0_DFP, 3.0_DFP]
  quad = obj%GetQuadrature(n=n + 1_I4B, quadType=qp%Gauss)
  fval = 1.0_DFP + 2.0_DFP * quad(:, 1) &
         + 1.5_DFP * (5.0_DFP * quad(:, 1)**3 - 3.0_DFP * quad(:, 1))
  ans = obj%Transform(n=n, coeff=fval, x=quad(:, 1), w=quad(:, 2), &
                      quadType=qp%Gauss)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "nodal values, Gauss")
END BLOCK

! Test 2: f(x) = x*x on [0, 2] gives 4/3 P0 + 2 P1 + 2/3 P2
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(0:n), expected(0:n)

  f => SquareFunc
  expected = [4.0_DFP / 3.0_DFP, 2.0_DFP, 2.0_DFP / 3.0_DFP]
  ans = obj%Transform(n=n, f=f, quadType=qp%Gauss, x1=0.0_DFP, &
                      x2=2.0_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "function on [0, 2]")
END BLOCK

CONTAINS

PURE FUNCTION SquareFunc(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION SquareFunc

END PROGRAM main
