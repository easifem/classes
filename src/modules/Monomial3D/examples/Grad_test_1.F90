!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Derivative of a 3D monomial as a polynomial
!
! The derivative of x^n1 y^n2 z^n3 along x is n1 x^(n1-1) y^n2 z^n3.
! It has a coefficient, so a Monomial3D_ cannot hold it. Assign the
! monomial to a Polynomial3D_ and call Grad(dim), or use the operator
! .Grad.
!
! The result agrees with EvalGradient of the monomial. Its value is
! computed here from GetCoeff and GetDegree, so the test checks Grad
! alone and not EvalScalar of the polynomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x0 = 2.0_DFP, y0 = 3.0_DFP, z0 = 0.5_DFP

TYPE(Monomial3D_) :: obj
TYPE(Polynomial3D_) :: p

CALL e%SetQuietMode(math%yes)

! f = x y^2 z^3
obj = Monomial3D(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                 varname3="z")
p = obj

! Test 1: derivatives along x, y and z
BLOCK
  TYPE(Polynomial3D_) :: ans
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  INTEGER(I4B) :: dim, n(3)

  DO dim = 1, 3
    ans = p%Grad(dim=dim)
    degree = ans%GetDegree()
    n = [1, 2, 3]
    n(dim) = n(dim) - 1
    CALL OK(SIZE(degree, 1) .EQ. 1, "one term")
    CALL OK(ALL(degree(1, :) .EQ. n), "degree")
    CALL OK(ALL(ABS(ans%GetCoeff() - REAL(dim, DFP)) .LT. tol), "coeff")
    CALL OK(ABS(Value(ans) - obj%EvalGradient(x0, y0, z0, dim)) &
            .LT. tol, "agrees with EvalGradient")
  END DO
END BLOCK

! Test 2: the operator .Grad. gives the same result
BLOCK
  TYPE(Polynomial3D_) :: ans

  ans = p.Grad.3
  CALL OK(ABS(Value(ans) - obj%EvalGradient(x0, y0, z0, 3)) &
          .LT. tol, ".Grad. 3 agrees with EvalGradient")
END BLOCK

! Test 3: the derivative of y^2 along x is 0
BLOCK
  TYPE(Monomial3D_) :: f
  TYPE(Polynomial3D_) :: q, ans

  f = Monomial3D(n1=0, n2=2, n3=0, varname1="x", varname2="y", &
                 varname3="z")
  q = f
  ans = q%Grad(dim=1)
  CALL OK(ABS(Value(ans)) .LT. tol, "power 0: zero")
  CALL OK(ABS(f%EvalGradient(x0, y0, z0, 1)) .LT. tol, &
          "power 0: EvalGradient is zero")
END BLOCK

CONTAINS

! Value of a polynomial at (x0, y0, z0) from its coefficients and powers
FUNCTION Value(poly) RESULT(ans)
  TYPE(Polynomial3D_), INTENT(IN) :: poly
  REAL(DFP) :: ans
  REAL(DFP), ALLOCATABLE :: coeff(:)
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)

  coeff = poly%GetCoeff()
  degree = poly%GetDegree()
  ans = SUM(coeff * x0**degree(:, 1) * y0**degree(:, 2) &
            * z0**degree(:, 3))
END FUNCTION Value

END PROGRAM main
