!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Value of a 2D monomial at a point
!
! EvalScalar(x, y) returns x**n1 * y**n2. It is elemental, so x and y
! can be arrays of the same shape.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial2D_Class, ONLY: Monomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Monomial2D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(n1=2, n2=3, varname1="x", varname2="y")

! Test 1: x^2 y^3 at (2, -1) is -4
BLOCK
  CALL OK(ABS(obj%EvalScalar(x=2.0_DFP, y=-1.0_DFP) + 4.0_DFP) .LT. tol, &
          "value at (2, -1)")
END BLOCK

! Test 2: the value is zero on the axes
BLOCK
  CALL OK(ABS(obj%EvalScalar(x=0.0_DFP, y=5.0_DFP)) .LT. tol, &
          "value at (0, 5)")
END BLOCK

! Test 3: elemental call on arrays of points
BLOCK
  REAL(DFP) :: x(3), y(3), ans(3)
  x = [1.0_DFP, 2.0_DFP, 0.5_DFP]
  y = [1.0_DFP, 1.0_DFP, 2.0_DFP]
  ans = obj%EvalScalar(x=x, y=y)
  CALL OK(ALL(ABS(ans - [1.0_DFP, 4.0_DFP, 2.0_DFP]) .LT. tol), &
          "elemental values")
END BLOCK

! Test 4: the constant monomial (n1 = n2 = 0) is 1
BLOCK
  TYPE(Monomial2D_) :: one
  CALL one%Initiate(n1=0, n2=0, varname1="x", varname2="y")
  CALL OK(ABS(one%EvalScalar(x=3.0_DFP, y=7.0_DFP) - 1.0_DFP) .LT. tol, &
          "constant monomial is 1")
END BLOCK

END PROGRAM main
