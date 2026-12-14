!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 3D polynomial with the Polynomial3D function
!
! Polynomial3D(coeff, degree, varname1, varname2, varname3) returns
! a Polynomial3D_ with the same content as Initiate.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B) :: degree(2, 3)
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = 4 x^2 z + 5 y
degree(1, :) = [2, 0, 1]
degree(2, :) = [0, 1, 0]
obj = Polynomial3D(coeff=[4.0_DFP, 5.0_DFP], degree=degree, &
                   varname1="x", varname2="y", varname3="z")

! Test 1: the terms are stored
BLOCK
  CALL OK(SIZE(obj%GetCoeff()) .EQ. 2, "two terms")
  CALL OK(ABS(CoeffOf(obj, [2, 0, 1]) - 4.0_DFP) .LT. tol, &
          "coeff of x^2 z")
  CALL OK(ABS(CoeffOf(obj, [0, 1, 0]) - 5.0_DFP) .LT. tol, "coeff of y")
END BLOCK

! Test 2: the variable names are stored
BLOCK
  TYPE(String) :: varname(3)
  varname = obj%GetVarname()
  CALL OK(varname(1)%chars() .EQ. "x" .AND. &
          varname(2)%chars() .EQ. "y" .AND. &
          varname(3)%chars() .EQ. "z", "variable names")
END BLOCK

! Test 3: same result as Initiate
BLOCK
  TYPE(Polynomial3D_) :: obj2
  CALL obj2%Initiate(coeff=[4.0_DFP, 5.0_DFP], degree=degree, &
                     varname1="x", varname2="y", varname3="z")
  CALL OK(ALL(obj2%GetDegree() .EQ. obj%GetDegree()), &
          "same degrees as Initiate")
  CALL OK(ALL(ABS(obj2%GetCoeff() - obj%GetCoeff()) .LT. tol), &
          "same coefficients as Initiate")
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
