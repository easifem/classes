!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the powers of the terms of a 3D polynomial
!
! GetDegree returns an array with one row per term and three
! columns: the powers of x, y and z. Rows follow the order of
! GetCoeff.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: shape and content for f = 2 y z
BLOCK
  INTEGER(I4B) :: degree(1, 3)
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  degree(1, :) = [0, 1, 1]
  obj = Polynomial3D(coeff=[2.0_DFP], degree=degree, varname1="x", &
                     varname2="y", varname3="z")
  ans = obj%GetDegree()
  CALL OK(SIZE(ans, 1) .EQ. 1 .AND. SIZE(ans, 2) .EQ. 3, "shape 1 x 3")
  CALL OK(ALL(ans(1, :) .EQ. [0, 1, 1]), "powers of y z")
END BLOCK

! Test 2: rows of GetDegree match the entries of GetCoeff
BLOCK
  INTEGER(I4B) :: degree(2, 3), ii
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  REAL(DFP), ALLOCATABLE :: coeff(:)
  LOGICAL :: isok
  degree(1, :) = [3, 0, 0]
  degree(2, :) = [0, 2, 0]
  obj = Polynomial3D(coeff=[7.0_DFP, 9.0_DFP], degree=degree, &
                     varname1="x", varname2="y", varname3="z")
  ans = obj%GetDegree()
  coeff = obj%GetCoeff()
  isok = SIZE(ans, 1) .EQ. 2
  DO ii = 1, SIZE(coeff)
    IF (ans(ii, 1) .EQ. 3) isok = isok .AND. coeff(ii) .EQ. 7.0_DFP
    IF (ans(ii, 2) .EQ. 2) isok = isok .AND. coeff(ii) .EQ. 9.0_DFP
  END DO
  CALL OK(isok, "rows match coefficients")
END BLOCK

! Test 3: an empty polynomial returns a 0 x 0 array
BLOCK
  TYPE(Polynomial3D_) :: empty
  CALL OK(SIZE(empty%GetDegree()) .EQ. 0, "empty polynomial")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
