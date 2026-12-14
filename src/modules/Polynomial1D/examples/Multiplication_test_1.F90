!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Product of 1D polynomials, monomials and scalars
!
! The operator * returns a Polynomial1D_ for a polynomial times a
! polynomial, a monomial or a scalar, and for a monomial times a
! scalar. A monomial times a monomial is a Monomial1D_ (see the
! Monomial1D module).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Polynomial1D_Class, ONLY: OPERATOR(*)
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial1D_) :: p, q
TYPE(Monomial1D_) :: x1

CALL e%SetQuietMode(math%yes)

! p = 1 + x, q = -1 + x, x1 = x
p = Polynomial1D(coeff=[1.0_DFP, 1.0_DFP], degree=[0_I4B, 1_I4B], &
                 varname="x")
q = Polynomial1D(coeff=[-1.0_DFP, 1.0_DFP], degree=[0_I4B, 1_I4B], &
                 varname="x")
x1 = Monomial1D(degree=1_I4B, varname="x")

! Test 1: polynomial * polynomial, (1 + x)(x - 1) = x^2 - 1
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = p * q
  CALL OK(ans%GetOrder() .EQ. 2_I4B, "p * q: order 2")
  CALL OK(ALL(ABS(ans%GetCoeff() - [-1.0_DFP, 0.0_DFP, 1.0_DFP]) &
              .LT. tol), "p * q: coefficients [-1, 0, 1]")
  CALL OK(ABS(ans%Eval(3.0_DFP) - 8.0_DFP) .LT. tol, "p * q at 3 is 8")
END BLOCK

! Test 2: polynomial * real and integer * polynomial
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = p * 2.0_DFP
  b = 3_I4B * p
  CALL OK(ALL(ABS(a%GetCoeff() - [2.0_DFP, 2.0_DFP]) .LT. tol), &
          "p * 2.0")
  CALL OK(ALL(ABS(b%GetCoeff() - [3.0_DFP, 3.0_DFP]) .LT. tol), &
          "3 * p")
END BLOCK

! Test 3: monomial * polynomial and polynomial * monomial
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = x1 * p
  b = p * x1
  CALL OK(ALL(a%GetDegree() .EQ. [1_I4B, 2_I4B]), "x * p: degrees")
  CALL OK(ABS(b%Eval(2.0_DFP) - 6.0_DFP) .LT. tol, "p * x at 2 is 6")
END BLOCK

! Test 4: monomial * scalar and scalar * monomial
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = x1 * 4.0_DFP
  b = 4_I4B * x1
  CALL OK(ALL(ABS(a%GetCoeff() - [4.0_DFP]) .LT. tol), "x * 4.0")
  CALL OK(ALL(b%GetDegree() .EQ. [1_I4B]), "4 * x: degree 1")
END BLOCK

CALL p%DEALLOCATE()
CALL q%DEALLOCATE()
END PROGRAM main
