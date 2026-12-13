!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a 3D polynomial at a point
!
! Eval(x, y, z) (binding EvalScalar) returns the value of the
! polynomial at (x, y, z). It is elemental, so x, y and z may be
! arrays of the same shape.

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
INTEGER(I4B) :: degree(3, 3)
TYPE(Polynomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = 2 x y + 3 z^2 - 1
degree(1, :) = [1, 1, 0]
degree(2, :) = [0, 0, 2]
degree(3, :) = [0, 0, 0]
obj = Polynomial3D(coeff=[2.0_DFP, 3.0_DFP, -1.0_DFP], degree=degree, &
                   varname1="x", varname2="y", varname3="z")

! Test 1: f(1, 2, 3) = 4 + 27 - 1 = 30
BLOCK
  CALL OK(ABS(obj%Eval(x=1.0_DFP, y=2.0_DFP, z=3.0_DFP) - 30.0_DFP) &
          .LT. tol, "f(1,2,3) = 30")
END BLOCK

! Test 2: the binding name EvalScalar gives the same value
BLOCK
  CALL OK(ABS(obj%EvalScalar(x=1.0_DFP, y=2.0_DFP, z=3.0_DFP) &
              - 30.0_DFP) .LT. tol, "EvalScalar(1,2,3) = 30")
END BLOCK

! Test 3: f(0, 0, 0) is the constant term
BLOCK
  CALL OK(ABS(obj%Eval(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP) + 1.0_DFP) &
          .LT. tol, "f(0,0,0) = -1")
END BLOCK

! Test 4: elemental call on arrays of points
BLOCK
  REAL(DFP) :: x(2), y(2), z(2), ans(2)
  x = [1.0_DFP, 2.0_DFP]
  y = [2.0_DFP, 0.5_DFP]
  z = [3.0_DFP, 1.0_DFP]
  ans = obj%Eval(x=x, y=y, z=z)
  ! f(2, 0.5, 1) = 2 + 3 - 1 = 4
  CALL OK(ALL(ABS(ans - [30.0_DFP, 4.0_DFP]) .LT. tol), &
          "elemental evaluation")
END BLOCK

! Test 5: an empty polynomial evaluates to 0
BLOCK
  TYPE(Polynomial3D_) :: empty
  CALL OK(ABS(empty%Eval(x=1.0_DFP, y=2.0_DFP, z=3.0_DFP)) .LT. tol, &
          "empty polynomial is 0")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
