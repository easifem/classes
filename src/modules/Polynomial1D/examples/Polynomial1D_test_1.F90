!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 1D polynomial from coefficients and degrees
!
! The function Polynomial1D sorts the terms by increasing degree.
! Terms with the same degree are merged: their coefficients are added.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: terms are sorted by degree, p = 1 + 2x + 3x^2
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[3.0_DFP, 1.0_DFP, 2.0_DFP], &
                   degree=[2_I4B, 0_I4B, 1_I4B], varname="x")
  CALL OK(ALL(p%GetDegree() .EQ. [0_I4B, 1_I4B, 2_I4B]), &
          "degrees sorted to [0, 1, 2]")
  CALL OK(ALL(ABS(p%GetCoeff() - [1.0_DFP, 2.0_DFP, 3.0_DFP]) &
              .LT. tol), "coefficients follow the degrees")
  CALL OK(p%GetOrder() .EQ. 2_I4B, "order is 2")
END BLOCK

! Test 2: terms with equal degree are merged, 1 + 2 x + 3 x = 1 + 5 x
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[2.0_DFP, 1.0_DFP, 3.0_DFP], &
                   degree=[1_I4B, 0_I4B, 1_I4B], varname="x")
  CALL OK(SIZE(p%GetDegree()) .EQ. 2_I4B, "two terms after merging")
  CALL OK(ALL(ABS(p%GetCoeff() - [1.0_DFP, 5.0_DFP]) .LT. tol), &
          "coefficients are [1, 5]")
END BLOCK

! Test 3: a single term, p = 4 x^3
BLOCK
  TYPE(Polynomial1D_) :: p

  p = Polynomial1D(coeff=[4.0_DFP], degree=[3_I4B], varname="t")
  CALL OK(ALL(p%GetDegree() .EQ. [3_I4B]), "degree is [3]")
  CALL OK(ABS(p%Eval(2.0_DFP) - 32.0_DFP) .LT. tol, "4 t^3 at 2 is 32")
END BLOCK

END PROGRAM main
