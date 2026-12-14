!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Partial derivative of a 3D polynomial as a polynomial
!
! obj%Grad(dim), or the operator obj .Grad. dim, returns the
! derivative of obj with respect to variable dim as a new
! Polynomial3D_. Terms that do not depend on variable dim get a zero
! coefficient; they are kept in the result.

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
INTEGER(I4B) :: degree(3, 3)
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = 3 x^2 y + 2 z^3 + 5
degree(1, :) = [2, 1, 0]
degree(2, :) = [0, 0, 3]
degree(3, :) = [0, 0, 0]
obj = Polynomial3D(coeff=[3.0_DFP, 2.0_DFP, 5.0_DFP], degree=degree, &
                   varname1="x", varname2="y", varname3="z")

! Test 1: df/dx = 6 x y
BLOCK
  TYPE(Polynomial3D_) :: df
  df = obj%Grad(1)
  CALL OK(ABS(CoeffOf(df, [1, 1, 0]) - 6.0_DFP) .LT. tol, &
          "df/dx: coeff of x y")
  CALL OK(ABS(CoeffOf(df, [0, 0, 3])) .LT. tol, &
          "df/dx: no z^3 term")
  CALL OK(df%GetOrder() .EQ. 3, "df/dx keeps the zero z^3 term")
END BLOCK

! Test 2: df/dy = 3 x^2
BLOCK
  TYPE(Polynomial3D_) :: df
  df = obj%Grad(2)
  CALL OK(ABS(CoeffOf(df, [2, 0, 0]) - 3.0_DFP) .LT. tol, &
          "df/dy: coeff of x^2")
END BLOCK

! Test 3: df/dz = 6 z^2, with the operator .Grad.
BLOCK
  TYPE(Polynomial3D_) :: df
  df = obj .Grad. 3
  CALL OK(ABS(CoeffOf(df, [0, 0, 2]) - 6.0_DFP) .LT. tol, &
          ".Grad. 3: coeff of z^2")
  CALL OK(ABS(CoeffOf(df, [2, 1, 0])) .LT. tol, &
          ".Grad. 3: no x^2 y term")
END BLOCK

! Test 4: the result keeps the variable names
BLOCK
  TYPE(Polynomial3D_) :: df
  TYPE(String) :: varname(3)
  df = obj%Grad(1)
  varname = df%GetVarname()
  CALL OK(varname(3)%chars() .EQ. "z", "variable names kept")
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
