!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Modal coefficients with Transform
!
! Transform returns the modal coefficients of degree 0 to n.
!
! - Transform(n, coeff, x, w, quadType) takes the nodal values coeff
!   at the n+1 quadrature points x with weights w.
! - Transform(n, f, quadType, x1, x2) takes a function f on [x1, x2]
!   and builds the quadrature itself.
!
! For lambda = 1, x^2 = (U(0) + U(2))/4.

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: nodal values of U(2) give the coefficients [0, 0, 1]
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2
  REAL(DFP) :: q(n + 1, 2), fval(0:n), ans(0:n), expected(0:n)

  q = obj%GetQuadrature(n + 1, Gauss)
  fval = 4.0_DFP * q(:, 1)**2 - 1.0_DFP
  expected = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  ans = obj%Transform(n, fval, q(:, 1), q(:, 2), Gauss)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "nodal values of U(2)")
END BLOCK

! Test 2: the function x^2 gives the coefficients [1/4, 0, 1/4]
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(0:n), expected(0:n)

  f => Square
  expected = [0.25_DFP, 0.0_DFP, 0.25_DFP]
  ans = obj%Transform(n, f, Gauss, -1.0_DFP, 1.0_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "function x^2")
  f => NULL()
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns x squared
PURE FUNCTION Square(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION Square

END PROGRAM main
