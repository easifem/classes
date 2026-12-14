!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Difference of 1D polynomials, monomials and scalars
!
! The operator - returns a Polynomial1D_. This test covers
! polynomial - scalar, polynomial - monomial, monomial - polynomial,
! monomial - monomial and the monomial and scalar pairs.
! Subtract_test_2 covers polynomial - polynomial and Subtract_test_3
! covers scalar - polynomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Polynomial1D_Class, ONLY: OPERATOR(-)
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial1D_) :: p
TYPE(Monomial1D_) :: x1, x2

CALL e%SetQuietMode(math%yes)

! p = 1 + 2x, x1 = x, x2 = x^2
p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP], degree=[0_I4B, 1_I4B], &
                 varname="x")
x1 = Monomial1D(degree=1_I4B, varname="x")
x2 = Monomial1D(degree=2_I4B, varname="x")

! Test 1: polynomial - real and polynomial - integer
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = p - 3.0_DFP
  b = p - 3_I4B
  CALL OK(ALL(ABS(a%GetCoeff() - [-2.0_DFP, 2.0_DFP]) .LT. tol), &
          "p - 3.0 = -2 + 2x")
  CALL OK(ALL(ABS(b%GetCoeff() - [-2.0_DFP, 2.0_DFP]) .LT. tol), &
          "p - 3 = -2 + 2x")
END BLOCK

! Test 2: polynomial - monomial, p - x^2 = 1 + 2x - x^2
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = p - x2
  CALL OK(ALL(ABS(ans%GetCoeff() - [1.0_DFP, 2.0_DFP, -1.0_DFP]) &
              .LT. tol), "p - x^2")
END BLOCK

! Test 3: monomial - polynomial, x^2 - p = -1 - 2x + x^2
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = x2 - p
  CALL OK(ALL(ABS(ans%GetCoeff() - [-1.0_DFP, -2.0_DFP, 1.0_DFP]) &
              .LT. tol), "x^2 - p")
END BLOCK

! Test 4: monomial - monomial, x^2 - x = -x + x^2
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = x2 - x1
  CALL OK(ALL(ans%GetDegree() .EQ. [1_I4B, 2_I4B]), "x^2 - x: degrees")
  CALL OK(ALL(ABS(ans%GetCoeff() - [-1.0_DFP, 1.0_DFP]) .LT. tol), &
          "x^2 - x: coefficients")
END BLOCK

! Test 5: monomial - scalar and scalar - monomial
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = x2 - 3.0_DFP
  b = 3_I4B - x2
  CALL OK(ABS(a%Eval(2.0_DFP) - 1.0_DFP) .LT. tol, "x^2 - 3.0 at 2")
  CALL OK(ABS(b%Eval(2.0_DFP) + 1.0_DFP) .LT. tol, "3 - x^2 at 2")
END BLOCK

CALL p%DEALLOCATE()
END PROGRAM main
