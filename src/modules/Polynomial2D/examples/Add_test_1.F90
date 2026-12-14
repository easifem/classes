!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add 2D polynomials, monomials and scalars
!
! OPERATOR(+) returns a Polynomial2D_. It accepts
!
! - polynomial + polynomial
! - polynomial + monomial, monomial + polynomial
! - monomial + monomial
! - polynomial + scalar, scalar + polynomial
! - monomial + scalar, scalar + monomial
!
! A scalar is an integer or a real of any kind. Equal terms are merged.
! The result takes the variable names of the left polynomial or
! monomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial2D_Class, ONLY: Monomial2D_
USE Polynomial2D_Class, ONLY: OPERATOR(+)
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

! Test 1: p + q = 1 + 5x + y; the x terms are merged
BLOCK
  TYPE(Polynomial2D_) :: r
  r = p + q
  CALL OK(SIZE(r%GetCoeff()) .EQ. 3, "p + q: three terms")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 14.0_DFP) .LT. tol, &
          "p + q at (2, 3)")
END BLOCK

! Test 2: p + m and m + p = 1 + 2x + xy
BLOCK
  TYPE(Polynomial2D_) :: r
  r = p + m
  CALL OK(ABS(r%EvalScalar(x0, y0) - 11.0_DFP) .LT. tol, "p + m")
  r = m + p
  CALL OK(ABS(r%EvalScalar(x0, y0) - 11.0_DFP) .LT. tol, "m + p")
END BLOCK

! Test 3: m + m = 2xy
BLOCK
  TYPE(Polynomial2D_) :: r
  r = m + m
  CALL OK(SIZE(r%GetCoeff()) .EQ. 1, "m + m: one term")
  CALL OK(ABS(r%EvalScalar(x0, y0) - 12.0_DFP) .LT. tol, "m + m")
END BLOCK

! Test 4: p + scalar and scalar + p, real and integer
BLOCK
  TYPE(Polynomial2D_) :: r
  r = p + 4.0_DFP
  CALL OK(ABS(r%EvalScalar(x0, y0) - 9.0_DFP) .LT. tol, "p + real")
  r = 4.0_DFP + p
  CALL OK(ABS(r%EvalScalar(x0, y0) - 9.0_DFP) .LT. tol, "real + p")
  r = p + 4_I4B
  CALL OK(ABS(r%EvalScalar(x0, y0) - 9.0_DFP) .LT. tol, "p + int")
  r = 4_I4B + p
  CALL OK(ABS(r%EvalScalar(x0, y0) - 9.0_DFP) .LT. tol, "int + p")
  CALL OK(SIZE(r%GetCoeff()) .EQ. 2, "constant merged")
END BLOCK

! Test 5: m + scalar and scalar + m, real and integer
BLOCK
  TYPE(Polynomial2D_) :: r
  r = m + 1.0_DFP
  CALL OK(ABS(r%EvalScalar(x0, y0) - 7.0_DFP) .LT. tol, "m + real")
  r = 1.0_DFP + m
  CALL OK(ABS(r%EvalScalar(x0, y0) - 7.0_DFP) .LT. tol, "real + m")
  r = m + 1_I4B
  CALL OK(ABS(r%EvalScalar(x0, y0) - 7.0_DFP) .LT. tol, "m + int")
  r = 1_I4B + m
  CALL OK(ABS(r%EvalScalar(x0, y0) - 7.0_DFP) .LT. tol, "int + m")
END BLOCK

CALL p%DEALLOCATE()
CALL q%DEALLOCATE()

END PROGRAM main
