!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 3D polynomial from coefficients and degrees
!
! Row i of degree holds the powers of x, y and z of term i, and
! coeff(i) is its coefficient. Initiate adds up the coefficients of
! terms with the same powers.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: f = 2 x y + 3 z^2 - 1 has three terms
BLOCK
  INTEGER(I4B) :: degree(3, 3)
  degree(1, :) = [1, 1, 0]
  degree(2, :) = [0, 0, 2]
  degree(3, :) = [0, 0, 0]
  CALL obj%Initiate(coeff=[2.0_DFP, 3.0_DFP, -1.0_DFP], &
                    degree=degree, varname1="x", varname2="y", &
                    varname3="z")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 3, "three terms")
  CALL OK(ABS(CoeffOf(obj, [1, 1, 0]) - 2.0_DFP) .LT. tol, "coeff of xy")
  CALL OK(ABS(CoeffOf(obj, [0, 0, 2]) - 3.0_DFP) .LT. tol, &
          "coeff of z^2")
  CALL OK(ABS(CoeffOf(obj, [0, 0, 0]) + 1.0_DFP) .LT. tol, &
          "constant term")
END BLOCK

! Test 2: the variable names are stored
BLOCK
  TYPE(String) :: varname(3)
  varname = obj%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "x" .AND. &
          varname(2)%chars() .EQ. "y" .AND. &
          varname(3)%chars() .EQ. "z", "variable names")
END BLOCK

! Test 3: adjacent terms with the same powers are merged
BLOCK
  INTEGER(I4B) :: degree(3, 3)
  degree(1, :) = [1, 0, 0]
  degree(2, :) = [1, 0, 0]
  degree(3, :) = [0, 1, 0]
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP, 5.0_DFP], &
                    degree=degree, varname1="x", varname2="y", &
                    varname3="z")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 2, "x + 2x merged")
  CALL OK(ABS(CoeffOf(obj, [1, 0, 0]) - 3.0_DFP) .LT. tol, "x + 2x = 3x")
END BLOCK

! Test 4: like terms are merged even when they are not next to each
! other in the input
BLOCK
  INTEGER(I4B) :: degree(3, 3)
  degree(1, :) = [1, 0, 0]
  degree(2, :) = [1, 1, 0]
  degree(3, :) = [1, 0, 0]
  CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                    degree=degree, varname1="x", varname2="y", &
                    varname3="z")
  CALL OK(ABS(CoeffOf(obj, [1, 0, 0]) - 4.0_DFP) .LT. tol, &
          "x + 3x = 4x")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 2, "non adjacent like terms merged")
END BLOCK

! Test 5: Initiate on an initiated object replaces its content
BLOCK
  INTEGER(I4B) :: degree(1, 3)
  degree(1, :) = [0, 0, 3]
  CALL obj%Initiate(coeff=[7.0_DFP], degree=degree, varname1="x", &
                    varname2="y", varname3="z")
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 1, "re-initiate: one term")
  CALL OK(ABS(CoeffOf(obj, [0, 0, 3]) - 7.0_DFP) .LT. tol, &
          "re-initiate: 7 z^3")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Sum of the coefficients of the terms with powers d
FUNCTION CoeffOf(p, d) RESULT(ans)
  TYPE(Polynomial3D_), INTENT(IN) :: p
  INTEGER(I4B), INTENT(IN) :: d(3)
  REAL(DFP) :: ans
  REAL(DFP), ALLOCATABLE :: c(:)
  INTEGER(I4B), ALLOCATABLE :: deg(:, :)
  INTEGER(I4B) :: ii
  c = p%GetCoeff()
  deg = p%GetDegree()
  ans = 0.0_DFP
  DO ii = 1, SIZE(c)
    IF (ALL(deg(ii, :) .EQ. d)) ans = ans + c(ii)
  END DO
END FUNCTION CoeffOf

END PROGRAM main
