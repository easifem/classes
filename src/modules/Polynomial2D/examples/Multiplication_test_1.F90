!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Multiply 2D polynomials, monomials and scalars
!
! OPERATOR(*) returns a Polynomial2D_. It accepts
!
! - polynomial * polynomial
! - polynomial * monomial, monomial * polynomial
! - polynomial * scalar, scalar * polynomial
! - monomial * scalar, scalar * monomial
!
! A scalar is an integer or a real of any kind. Equal terms of the
! product are merged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Polynomial2D_Class, ONLY: OPERATOR(*)
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x0 = 2.0_DFP, y0 = 3.0_DFP
TYPE(Polynomial2D_) :: p, q
TYPE(Monomial2D_) :: m
INTEGER(I4B) :: degree(2, 2)

CALL e%SetQuietMode(math%yes)

! p = 1 + 2x, q = 3x + y
degree(:, 1) = [0, 1]
degree(:, 2) = [0, 0]
CALL p%Initiate(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                varname1="x", varname2="y")
degree(:, 1) = [1, 0]
degree(:, 2) = [0, 1]
CALL q%Initiate(coeff=[3.0_DFP, 1.0_DFP], degree=degree, &
                varname1="x", varname2="y")
! m = x y
CALL m%Initiate(n1=1, n2=1, varname1="x", varname2="y")

! Test 1: p * q = 3x + y + 6x^2 + 2xy
BLOCK
  TYPE(Polynomial2D_) :: r
  r = p * q
  CALL OK(SIZE(r%GetCoeff()) .EQ. 4, "p * q: four terms")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 45.0_DFP) .LT. tol, "p * q")
  CALL OK(r%GetOrder() .EQ. 2, "p * q: order 2")
END BLOCK

! Test 2: p * m and m * p = xy + 2x^2 y
BLOCK
  TYPE(Polynomial2D_) :: r
  r = p * m
  CALL OK(ABS(r%EvalScalar(x0, y0) - 30.0_DFP) .LT. tol, "p * m")
  r = m * p
  CALL OK(ABS(r%EvalScalar(x0, y0) - 30.0_DFP) .LT. tol, "m * p")
END BLOCK

! Test 3: p * scalar and scalar * p, real and integer
BLOCK
  TYPE(Polynomial2D_) :: r
  r = p * 2.0_DFP
  CALL OK(ABS(r%EvalScalar(x0, y0) - 10.0_DFP) .LT. tol, "p * real")
  r = 2.0_DFP * p
  CALL OK(ABS(r%EvalScalar(x0, y0) - 10.0_DFP) .LT. tol, "real * p")
  r = p * 2_I4B
  CALL OK(ABS(r%EvalScalar(x0, y0) - 10.0_DFP) .LT. tol, "p * int")
  r = 2_I4B * p
  CALL OK(ABS(r%EvalScalar(x0, y0) - 10.0_DFP) .LT. tol, "int * p")
END BLOCK

! Test 4: m * scalar and scalar * m, real and integer
BLOCK
  TYPE(Polynomial2D_) :: r
  r = m * 3.0_DFP
  CALL OK(ABS(r%EvalScalar(x0, y0) - 18.0_DFP) .LT. tol, "m * real")
  r = 3.0_DFP * m
  CALL OK(ABS(r%EvalScalar(x0, y0) - 18.0_DFP) .LT. tol, "real * m")
  r = m * 3_I4B
  CALL OK(ABS(r%EvalScalar(x0, y0) - 18.0_DFP) .LT. tol, "m * int")
  r = 3_I4B * m
  CALL OK(ABS(r%EvalScalar(x0, y0) - 18.0_DFP) .LT. tol, "int * m")
END BLOCK

CALL p%DEALLOCATE()
CALL q%DEALLOCATE()

END PROGRAM main
