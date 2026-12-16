!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Multiply two 2D monomials next to Polynomial2D_Class
!
! The product of two monomials is a Monomial2D_, also in a scope that
! uses OPERATOR(*) of Polynomial2D_Class. The product can be assigned to
! a Polynomial2D_, which then has one term with coefficient 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial2D_Class, ONLY: Monomial2D_
USE Polynomial2D_Class, ONLY: OPERATOR(*)
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x0 = 2.0_DFP, y0 = 3.0_DFP
TYPE(Monomial2D_) :: m1, m2

CALL e%SetQuietMode(math%yes)

! m1 = x y, m2 = x^2
CALL m1%Initiate(n1=1, n2=1, varname1="x", varname2="y")
CALL m2%Initiate(n1=2, n2=0, varname1="x", varname2="y")

! Test 1: the product is a monomial, x^3 y
BLOCK
  TYPE(Monomial2D_) :: r
  r = m1 * m2
  CALL OK(ALL(r%GetDegree() .EQ. [3, 1]), "monomial: degree")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 24.0_DFP) .LT. tol, &
          "monomial: value")
END BLOCK

! Test 2: assign the product to a polynomial
BLOCK
  TYPE(Polynomial2D_) :: r
  r = m1 * m2
  CALL OK(SIZE(r%GetCoeff()) .EQ. 1, "polynomial: one term")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 24.0_DFP) .LT. tol, &
          "polynomial: value")
END BLOCK

! Test 3: the product in a longer expression, 2 x^3 y
BLOCK
  TYPE(Polynomial2D_) :: r
  r = 2.0_DFP * (m1 * m2)
  CALL OK(ABS(r%EvalScalar(x0, y0) - 48.0_DFP) .LT. tol, &
          "real * (m1 * m2)")
END BLOCK

END PROGRAM main
