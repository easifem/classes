!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Products with an empty 1D polynomial
!
! A polynomial without terms counts as zero, so every product with it is
! the zero polynomial.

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
TYPE(Polynomial1D_) :: empty, q
TYPE(Monomial1D_) :: x2

CALL e%SetQuietMode(math%yes)

! empty has no terms, q = 3x + 4x^2, x2 = x^2
q = Polynomial1D(coeff=[3.0_DFP, 4.0_DFP], degree=[1_I4B, 2_I4B], &
                 varname="x")
x2 = Monomial1D(degree=2_I4B, varname="x")

! Test 1: empty * scalar and scalar * empty
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = empty * 5.0_DFP
  b = 5_I4B * empty
  CALL OK(ALL(a%GetDegree() .EQ. [0_I4B]), "empty * 5.0: degree 0")
  CALL OK(ABS(a%Eval(3.0_DFP)) .LT. tol, "empty * 5.0 is 0")
  CALL OK(ABS(b%Eval(3.0_DFP)) .LT. tol, "5 * empty is 0")
END BLOCK

! Test 2: empty * q, q * empty and empty * empty
BLOCK
  TYPE(Polynomial1D_) :: a, b, c

  a = empty * q
  b = q * empty
  c = empty * empty
  CALL OK(ABS(a%Eval(3.0_DFP)) .LT. tol, "empty * q is 0")
  CALL OK(ABS(b%Eval(3.0_DFP)) .LT. tol, "q * empty is 0")
  CALL OK(ABS(c%Eval(3.0_DFP)) .LT. tol, "empty * empty is 0")
END BLOCK

! Test 3: empty * monomial and monomial * empty
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = empty * x2
  b = x2 * empty
  CALL OK(ABS(a%Eval(3.0_DFP)) .LT. tol, "empty * x^2 is 0")
  CALL OK(ABS(b%Eval(3.0_DFP)) .LT. tol, "x^2 * empty is 0")
END BLOCK

CALL q%DEALLOCATE()
END PROGRAM main
