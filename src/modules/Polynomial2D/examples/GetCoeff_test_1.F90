!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Coefficients of the terms of a 2D polynomial
!
! GetCoeff returns one coefficient per term, in the order of the rows
! of GetDegree. An empty polynomial gives an array of size 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: p = 3x^2 y + 1 - 2x, sorted to 1 - 2x + 3x^2 y
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(3, 2)
  REAL(DFP), ALLOCATABLE :: c(:)
  degree(:, 1) = [2, 0, 1]
  degree(:, 2) = [1, 0, 0]
  CALL obj%Initiate(coeff=[3.0_DFP, 1.0_DFP, -2.0_DFP], &
                    degree=degree, varname1="x", varname2="y")
  c = obj%GetCoeff()
  CALL OK(ALL(ABS(c - [1.0_DFP, -2.0_DFP, 3.0_DFP]) .LT. tol), &
          "coefficients")
END BLOCK

! Test 2: empty polynomial
BLOCK
  TYPE(Polynomial2D_) :: obj
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 0, "empty")
END BLOCK

END PROGRAM main
