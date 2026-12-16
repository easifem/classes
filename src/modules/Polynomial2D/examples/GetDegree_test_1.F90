!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Powers of the terms of a 2D polynomial
!
! GetDegree returns an array of shape (n, 2), where n is the number of
! terms. Row i holds the powers of x and y of term i. The rows are
! sorted by the power of x. An empty polynomial gives shape (0, 2).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: p = 3x^2 y + 1 + 2x y^3
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B) :: degree(3, 2)
  INTEGER(I4B), ALLOCATABLE :: d(:, :)
  degree(:, 1) = [2, 0, 1]
  degree(:, 2) = [1, 0, 3]
  CALL obj%Initiate(coeff=[3.0_DFP, 1.0_DFP, 2.0_DFP], degree=degree, &
                    varname1="x", varname2="y")
  d = obj%GetDegree()
  CALL OK(ALL(SHAPE(d) .EQ. [3, 2]), "shape")
  CALL OK(ALL(d(:, 1) .EQ. [0, 1, 2]), "x powers")
  CALL OK(ALL(d(:, 2) .EQ. [0, 3, 1]), "y powers")
END BLOCK

! Test 2: empty polynomial
BLOCK
  TYPE(Polynomial2D_) :: obj
  INTEGER(I4B), ALLOCATABLE :: d(:, :)
  d = obj%GetDegree()
  CALL OK(SIZE(d) .EQ. 0, "empty")
  CALL OK(ALL(SHAPE(d) .EQ. [0, 2]), "empty: shape")
END BLOCK

END PROGRAM main
