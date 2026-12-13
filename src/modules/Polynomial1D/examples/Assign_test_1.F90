!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Assign a polynomial, a monomial or a scalar to a polynomial
!
! The assignment = copies a Polynomial1D_, turns a Monomial1D_ into a
! polynomial with coefficient 1, and turns a scalar into a constant
! polynomial.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: polynomial to polynomial
BLOCK
  TYPE(Polynomial1D_) :: p, q

  p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP], degree=[0_I4B, 1_I4B], &
                   varname="x")
  q = p
  CALL OK(ALL(q%GetDegree() .EQ. [0_I4B, 1_I4B]), "copy: degrees")
  CALL OK(ALL(ABS(q%GetCoeff() - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "copy: coefficients")
END BLOCK

! Test 2: monomial to polynomial, x^3 has coefficient 1
BLOCK
  TYPE(Polynomial1D_) :: p
  TYPE(Monomial1D_) :: x3

  x3 = Monomial1D(degree=3_I4B, varname="x")
  p = x3
  CALL OK(ALL(p%GetDegree() .EQ. [3_I4B]), "monomial: degree 3")
  CALL OK(ALL(ABS(p%GetCoeff() - [1.0_DFP]) .LT. tol), &
          "monomial: coefficient 1")
END BLOCK

! Test 3: real to polynomial
BLOCK
  TYPE(Polynomial1D_) :: p

  p = 2.5_DFP
  CALL OK(ALL(p%GetDegree() .EQ. [0_I4B]), "real: degree 0")
  CALL OK(ABS(p%Eval(7.0_DFP) - 2.5_DFP) .LT. tol, "real: value 2.5")
END BLOCK

! Test 4: integer to polynomial
BLOCK
  TYPE(Polynomial1D_) :: p

  p = 4_I4B
  CALL OK(ALL(ABS(p%GetCoeff() - [4.0_DFP]) .LT. tol), &
          "integer: coefficient 4")
END BLOCK

! Test 5: assigning a smaller polynomial replaces all terms
BLOCK
  TYPE(Polynomial1D_) :: p, q

  p = Polynomial1D(coeff=[1.0_DFP, 1.0_DFP, 1.0_DFP], &
                   degree=[0_I4B, 1_I4B, 2_I4B], varname="x")
  q = Polynomial1D(coeff=[6.0_DFP], degree=[1_I4B], varname="x")
  p = q
  CALL OK(ALL(p%GetDegree() .EQ. [1_I4B]), "smaller copy: degree 1")
END BLOCK

END PROGRAM main
