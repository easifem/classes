!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 2D polynomial from coefficients and degrees
!
! Initiate builds
!
!   p(x, y) = sum_i coeff(i) * x**degree(i, 1) * y**degree(i, 2)
!
! Row i of degree holds the powers of x and y of term i. The terms are
! sorted by the power of x. Terms with the same powers are merged and
! their coefficients are added.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + 2x + 3x^2 y, terms given out of order
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(3, 2)
  INTEGER(I4B), ALLOCATABLE :: d(:, :)
  REAL(DFP), ALLOCATABLE :: c(:)
  TYPE(String) :: varname(2)

  degree(:, 1) = [2, 0, 1]
  degree(:, 2) = [1, 0, 0]
  CALL obj%Initiate(coeff=[3.0_DFP, 1.0_DFP, 2.0_DFP], degree=degree, &
                    varname1="x", varname2="y")

  d = obj%GetDegree()
  c = obj%GetCoeff()
  CALL OK(ALL(d(:, 1) .EQ. [0, 1, 2]), "sorted: x powers")
  CALL OK(ALL(d(:, 2) .EQ. [0, 0, 1]), "sorted: y powers")
  CALL OK(ALL(ABS(c - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "sorted: coefficients")
  varname = obj%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "x", "varname 1")
  CALL OK(varname(2)%chars() .EQ. "y", "varname 2")
END BLOCK

! Test 2: repeated terms are merged, 2x + 1 + 4x = 1 + 6x
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(3, 2)
  INTEGER(I4B), ALLOCATABLE :: d(:, :)
  REAL(DFP), ALLOCATABLE :: c(:)

  degree(:, 1) = [1, 0, 1]
  degree(:, 2) = [0, 0, 0]
  CALL obj%Initiate(coeff=[2.0_DFP, 1.0_DFP, 4.0_DFP], degree=degree, &
                    varname1="x", varname2="y")

  d = obj%GetDegree()
  c = obj%GetCoeff()
  CALL OK(SIZE(c) .EQ. 2, "merged: two terms")
  CALL OK(ALL(d(:, 1) .EQ. [0, 1]), "merged: x powers")
  CALL OK(ALL(ABS(c - [1.0_DFP, 6.0_DFP]) .LT. tol), &
          "merged: coefficients")
END BLOCK

! Test 3: repeated terms with the same x power but between them a term
! with another y power: x + x y + x = 2x + x y
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(3, 2)
  REAL(DFP), ALLOCATABLE :: c(:)

  degree(:, 1) = [1, 1, 1]
  degree(:, 2) = [0, 1, 0]
  CALL obj%Initiate(coeff=[1.0_DFP, 1.0_DFP, 1.0_DFP], degree=degree, &
                    varname1="x", varname2="y")

  c = obj%GetCoeff()
  CALL OK(SIZE(c) .EQ. 2, "merged with y powers: two terms")
  CALL OK(ABS(obj%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 10.0_DFP) &
          .LT. tol, "merged with y powers: value at (2, 3)")
END BLOCK

! Test 4: a second call replaces the old content
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(1, 2)

  degree(1, :) = [1, 1]
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP], &
                    degree=RESHAPE([0, 2, 0, 0], [2, 2]), &
                    varname1="x", varname2="y")
  CALL obj%Initiate(coeff=[5.0_DFP], degree=degree, &
                    varname1="s", varname2="t")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 1, "re-initiate: one term")
  CALL OK(ABS(obj%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 30.0_DFP) &
          .LT. tol, "re-initiate: 5 s t at (2, 3)")
END BLOCK

END PROGRAM main
