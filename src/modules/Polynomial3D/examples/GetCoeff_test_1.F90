!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the coefficients of a 3D polynomial
!
! GetCoeff returns one coefficient per term, in the order of the
! rows of GetDegree.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: f = -4 x z has the coefficient -4
BLOCK
  INTEGER(I4B) :: degree(1, 3)
  REAL(DFP), ALLOCATABLE :: coeff(:)
  degree(1, :) = [1, 0, 1]
  obj = Polynomial3D(coeff=[-4.0_DFP], degree=degree, varname1="x", &
                     varname2="y", varname3="z")
  coeff = obj%GetCoeff()
  CALL OK(SIZE(coeff) .EQ. 1, "one coefficient")
  CALL OK(ABS(coeff(1) + 4.0_DFP) .LT. tol, "coefficient -4")
END BLOCK

! Test 2: the sum of the coefficients is f(1, 1, 1)
BLOCK
  INTEGER(I4B) :: degree(3, 3)
  degree(1, :) = [1, 0, 0]
  degree(2, :) = [0, 1, 0]
  degree(3, :) = [0, 0, 1]
  obj = Polynomial3D(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                     degree=degree, varname1="x", varname2="y", &
                     varname3="z")
  CALL OK(ABS(SUM(obj%GetCoeff()) - 6.0_DFP) .LT. tol, &
          "sum of coefficients")
END BLOCK

! Test 3: an empty polynomial returns a size-0 array
BLOCK
  TYPE(Polynomial3D_) :: empty
  CALL OK(SIZE(empty%GetCoeff()) .EQ. 0, "empty polynomial")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
