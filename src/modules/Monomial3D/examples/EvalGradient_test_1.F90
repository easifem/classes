!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a partial derivative of a 3D monomial
!
! EvalGradient(x, y, z, dim) returns the derivative of
! x^n1 y^n2 z^n3 with respect to variable dim (1, 2 or 3) at (x, y, z).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x = 2.0_DFP, y = 3.0_DFP, z = 0.5_DFP
TYPE(Monomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = x y^2 z^3
obj = Monomial3D(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                 varname3="z")

! Test 1: df/dx = y^2 z^3 = 9 * 0.125 = 1.125
BLOCK
  CALL OK(ABS(obj%EvalGradient(x=x, y=y, z=z, dim=1) - 1.125_DFP) &
          .LT. tol, "df/dx")
END BLOCK

! Test 2: df/dy = 2 x y z^3 = 2 * 2 * 3 * 0.125 = 1.5
BLOCK
  CALL OK(ABS(obj%EvalGradient(x=x, y=y, z=z, dim=2) - 1.5_DFP) &
          .LT. tol, "df/dy")
END BLOCK

! Test 3: df/dz = 3 x y^2 z^2 = 3 * 2 * 9 * 0.25 = 13.5
BLOCK
  CALL OK(ABS(obj%EvalGradient(x=x, y=y, z=z, dim=3) - 13.5_DFP) &
          .LT. tol, "df/dz")
END BLOCK

! Test 4: the derivative in a variable with power 0 is zero
BLOCK
  TYPE(Monomial3D_) :: g
  ! g = y^2
  g = Monomial3D(n1=0, n2=2, n3=0, varname1="x", varname2="y", &
                 varname3="z")
  CALL OK(ABS(g%EvalGradient(x=x, y=y, z=z, dim=1)) .LT. tol, &
          "dg/dx = 0")
  CALL OK(ABS(g%EvalGradient(x=x, y=y, z=z, dim=2) - 6.0_DFP) .LT. tol, &
          "dg/dy = 2y")
END BLOCK

END PROGRAM main
