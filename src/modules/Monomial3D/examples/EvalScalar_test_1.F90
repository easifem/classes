!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a 3D monomial at a point
!
! EvalScalar (also called through the generic Eval) returns
! x^n1 * y^n2 * z^n3. It is elemental, so x, y and z can be arrays.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Monomial3D_Class, ONLY: Monomial3D
USE Monomial3D_Class, ONLY: Monomial3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Monomial3D_) :: obj

CALL e%SetQuietMode(math%yes)

! f = x y^2 z^3
obj = Monomial3D(n1=1, n2=2, n3=3, varname1="x", varname2="y", &
                 varname3="z")

! Test 1: value at one point, 2 * 3^2 * 0.5^3 = 2.25
BLOCK
  REAL(DFP) :: ans
  ans = obj%EvalScalar(x=2.0_DFP, y=3.0_DFP, z=0.5_DFP)
  CALL OK(ABS(ans - 2.25_DFP) .LT. tol, "EvalScalar at (2, 3, 0.5)")
  ans = obj%Eval(x=2.0_DFP, y=3.0_DFP, z=0.5_DFP)
  CALL OK(ABS(ans - 2.25_DFP) .LT. tol, "Eval at (2, 3, 0.5)")
END BLOCK

! Test 2: value is zero when a variable with a positive power is zero
BLOCK
  CALL OK(ABS(obj%Eval(x=0.0_DFP, y=3.0_DFP, z=1.0_DFP)) .LT. tol, &
          "x = 0 gives 0")
END BLOCK

! Test 3: the constant monomial is 1 everywhere, also at the origin
BLOCK
  TYPE(Monomial3D_) :: one
  one = Monomial3D(n1=0, n2=0, n3=0, varname1="x", varname2="y", &
                   varname3="z")
  CALL OK(ABS(one%Eval(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP) - 1.0_DFP) &
          .LT. tol, "constant at origin is 1")
END BLOCK

! Test 4: elemental call with arrays of points
BLOCK
  REAL(DFP) :: x(2), y(2), z(2), ans(2)
  x = [1.0_DFP, 2.0_DFP]
  y = [1.0_DFP, 1.0_DFP]
  z = [1.0_DFP, 2.0_DFP]
  ans = obj%Eval(x=x, y=y, z=z)
  CALL OK(ALL(ABS(ans - [1.0_DFP, 16.0_DFP]) .LT. tol), &
          "elemental values")
END BLOCK

END PROGRAM main
