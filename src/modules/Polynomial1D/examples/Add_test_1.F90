!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sum of 1D polynomials, monomials and scalars
!
! The operator + returns a Polynomial1D_ for every pair of
! Polynomial1D_, Monomial1D_ and scalar (integer or real).
! Terms with the same degree are merged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D
USE Monomial1D_Class, ONLY: Monomial1D_
USE Polynomial1D_Class, ONLY: OPERATOR(+)
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial1D_) :: p, q
TYPE(Monomial1D_) :: x2

CALL e%SetQuietMode(math%yes)

! p = 1 + 2x, q = 3x + 4x^2, x2 = x^2
p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP], degree=[0_I4B, 1_I4B], &
                 varname="x")
q = Polynomial1D(coeff=[3.0_DFP, 4.0_DFP], degree=[1_I4B, 2_I4B], &
                 varname="x")
x2 = Monomial1D(degree=2_I4B, varname="x")

! Test 1: polynomial + polynomial, p + q = 1 + 5x + 4x^2
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = p + q
  CALL OK(ALL(ans%GetDegree() .EQ. [0_I4B, 1_I4B, 2_I4B]), &
          "p + q: degrees")
  CALL OK(ALL(ABS(ans%GetCoeff() - [1.0_DFP, 5.0_DFP, 4.0_DFP]) &
              .LT. tol), "p + q: coefficients")
END BLOCK

! Test 2: polynomial + real and real + polynomial, 1 + 2x + 2 = 3 + 2x
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = p + 2.0_DFP
  b = 2.0_DFP + p
  CALL OK(ALL(ABS(a%GetCoeff() - [3.0_DFP, 2.0_DFP]) .LT. tol), &
          "p + 2.0")
  CALL OK(ALL(ABS(b%GetCoeff() - [3.0_DFP, 2.0_DFP]) .LT. tol), &
          "2.0 + p")
END BLOCK

! Test 3: polynomial + integer, no constant term: q + 1 = 1 + 3x + 4x^2
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = q + 1_I4B
  b = 1_I4B + q
  CALL OK(ALL(a%GetDegree() .EQ. [0_I4B, 1_I4B, 2_I4B]), "q + 1: degrees")
  CALL OK(ABS(a%Eval(1.0_DFP) - 8.0_DFP) .LT. tol, "q + 1 at 1 is 8")
  CALL OK(ABS(b%Eval(1.0_DFP) - 8.0_DFP) .LT. tol, "1 + q at 1 is 8")
END BLOCK

! Test 4: polynomial + monomial and monomial + polynomial
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = p + x2
  b = x2 + p
  CALL OK(ALL(ABS(a%GetCoeff() - [1.0_DFP, 2.0_DFP, 1.0_DFP]) &
              .LT. tol), "p + x^2")
  CALL OK(ABS(b%Eval(2.0_DFP) - 9.0_DFP) .LT. tol, "x^2 + p at 2 is 9")
END BLOCK

! Test 5: monomial + monomial, x^2 + x^2 = 2x^2
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = x2 + x2
  CALL OK(ALL(ans%GetDegree() .EQ. [2_I4B]), "x^2 + x^2: degree")
  CALL OK(ALL(ABS(ans%GetCoeff() - [2.0_DFP]) .LT. tol), &
          "x^2 + x^2: coefficient 2")
END BLOCK

! Test 6: monomial + scalar and scalar + monomial
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = x2 + 3.0_DFP
  b = 3_I4B + x2
  CALL OK(ABS(a%Eval(2.0_DFP) - 7.0_DFP) .LT. tol, "x^2 + 3.0 at 2")
  CALL OK(ABS(b%Eval(2.0_DFP) - 7.0_DFP) .LT. tol, "3 + x^2 at 2")
END BLOCK

CALL p%DEALLOCATE()
CALL q%DEALLOCATE()
END PROGRAM main
