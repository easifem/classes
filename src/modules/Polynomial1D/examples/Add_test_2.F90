!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Sums with an empty 1D polynomial
!
! A polynomial without terms counts as zero in a sum.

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
USE String_Class, ONLY: String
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

! Test 1: empty + scalar and scalar + empty are constants
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = empty + 1.0_DFP
  b = 2_I4B + empty
  CALL OK(ALL(a%GetDegree() .EQ. [0_I4B]), "empty + 1.0: degree 0")
  CALL OK(ABS(a%Eval(3.0_DFP) - 1.0_DFP) .LT. tol, "empty + 1.0 is 1")
  CALL OK(ABS(b%Eval(3.0_DFP) - 2.0_DFP) .LT. tol, "2 + empty is 2")
END BLOCK

! Test 2: empty + q and q + empty are q, with the variable name of q
BLOCK
  TYPE(Polynomial1D_) :: a, b
  TYPE(String) :: astr

  a = empty + q
  b = q + empty
  CALL OK(ALL(a%GetDegree() .EQ. [1_I4B, 2_I4B]), "empty + q: degrees")
  CALL OK(ABS(a%Eval(1.0_DFP) - 7.0_DFP) .LT. tol, "empty + q at 1 is 7")
  CALL OK(ABS(b%Eval(1.0_DFP) - 7.0_DFP) .LT. tol, "q + empty at 1 is 7")
  astr = a%GetVarName()
  CALL OK(astr%chars() .EQ. "x", "empty + q: variable name is x")
END BLOCK

! Test 3: empty + empty is the zero polynomial
BLOCK
  TYPE(Polynomial1D_) :: ans

  ans = empty + empty
  CALL OK(ALL(ans%GetDegree() .EQ. [0_I4B]), "empty + empty: degree 0")
  CALL OK(ABS(ans%Eval(3.0_DFP)) .LT. tol, "empty + empty is 0")
END BLOCK

! Test 4: empty + monomial and monomial + empty are the monomial
BLOCK
  TYPE(Polynomial1D_) :: a, b

  a = empty + x2
  b = x2 + empty
  CALL OK(ABS(a%Eval(3.0_DFP) - 9.0_DFP) .LT. tol, "empty + x^2 at 3")
  CALL OK(ABS(b%Eval(3.0_DFP) - 9.0_DFP) .LT. tol, "x^2 + empty at 3")
END BLOCK

CALL q%DEALLOCATE()
END PROGRAM main
