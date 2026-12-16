!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Derivative of a 2D monomial as a polynomial
!
! The derivative of x^n1 y^n2 along x is n1 x^(n1-1) y^n2. It has a
! coefficient, so a Monomial2D_ cannot hold it. Assign the monomial to
! a Polynomial2D_ and call Grad(dim), or use the operator .Grad.
!
! The result agrees with EvalGradient of the monomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x0 = 2.0_DFP, y0 = 3.0_DFP

TYPE(Monomial2D_) :: obj
TYPE(Polynomial2D_) :: p

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")
p = obj

! Test 1: derivative along x is 2 x y^3
BLOCK
  TYPE(Polynomial2D_) :: ans
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  ans = p%Grad(dim=1)
  degree = ans%GetDegree()
  CALL OK(SIZE(degree, 1) .EQ. 1, "dim 1: one term")
  CALL OK(ALL(degree(1, :) .EQ. [1, 3]), "dim 1: degree")
  CALL OK(ALL(ABS(ans%GetCoeff() - 2.0_DFP) .LT. tol), "dim 1: coeff")
  CALL OK(ABS(ans%EvalScalar(x0, y0) - obj%EvalGradient(x0, y0, 1)) &
          .LT. tol, "dim 1: agrees with EvalGradient")
END BLOCK

! Test 2: derivative along y is 3 x^2 y^2, with the operator .Grad.
BLOCK
  TYPE(Polynomial2D_) :: ans
  TYPE(String) :: varname(2)
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  ans = p.Grad.2
  degree = ans%GetDegree()
  varname = ans%GetVarname()
  CALL OK(ALL(degree(1, :) .EQ. [2, 2]), "dim 2: degree")
  CALL OK(ALL(ABS(ans%GetCoeff() - 3.0_DFP) .LT. tol), "dim 2: coeff")
  CALL OK(ABS(ans%EvalScalar(x0, y0) - obj%EvalGradient(x0, y0, 2)) &
          .LT. tol, "dim 2: agrees with EvalGradient")
  CALL OK(varname(1)%chars() .EQ. "x" .AND. varname(2)%chars() .EQ. "y", &
          "dim 2: variable names kept")
END BLOCK

! Test 3: the derivative of y^2 along x is 0
BLOCK
  TYPE(Monomial2D_) :: f
  TYPE(Polynomial2D_) :: q, ans
  CALL f%Initiate(n1=0, n2=2, varname1="x", varname2="y")
  q = f
  ans = q%Grad(dim=1)
  CALL OK(ABS(ans%EvalScalar(1.0_DFP, y0)) .LT. tol, "power 0: zero")
  CALL OK(ABS(f%EvalGradient(1.0_DFP, y0, 1)) .LT. tol, &
          "power 0: EvalGradient is zero")
END BLOCK

END PROGRAM main
