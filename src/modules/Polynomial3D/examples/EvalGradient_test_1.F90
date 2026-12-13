!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a partial derivative of a 3D polynomial
!
! EvalGradient(x, y, z, dim) returns the derivative of the polynomial
! with respect to variable dim (1, 2 or 3) at (x, y, z).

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
REAL(DFP), PARAMETER :: x = 1.0_DFP, y = 2.0_DFP, z = 3.0_DFP
INTEGER(I4B) :: degree(3, 3)
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = 2 x y + 3 z^2 - 1
degree(1, :) = [1, 1, 0]
degree(2, :) = [0, 0, 2]
degree(3, :) = [0, 0, 0]
obj = Polynomial3D(coeff=[2.0_DFP, 3.0_DFP, -1.0_DFP], degree=degree, &
                   varname1="x", varname2="y", varname3="z")

! Test 1: df/dx = 2 y = 4
BLOCK
  CALL OK(ABS(obj%EvalGradient(x=x, y=y, z=z, dim=1) - 4.0_DFP) &
          .LT. tol, "df/dx = 4")
END BLOCK

! Test 2: df/dy = 2 x = 2
BLOCK
  CALL OK(ABS(obj%EvalGradient(x=x, y=y, z=z, dim=2) - 2.0_DFP) &
          .LT. tol, "df/dy = 2")
END BLOCK

! Test 3: df/dz = 6 z = 18
BLOCK
  CALL OK(ABS(obj%EvalGradient(x=x, y=y, z=z, dim=3) - 18.0_DFP) &
          .LT. tol, "df/dz = 18")
END BLOCK

! Test 4: the derivative of an empty polynomial is 0
BLOCK
  TYPE(Polynomial3D_) :: empty
  CALL OK(ABS(empty%EvalGradient(x=x, y=y, z=z, dim=1)) .LT. tol, &
          "empty polynomial")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
