!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Value of a 2D polynomial at a point
!
! EvalScalar(x, y) returns
!
!   p(x, y) = sum_i coeff(i) * x**degree(i, 1) * y**degree(i, 2)
!
! EvalScalar is elemental, so x and y can be arrays of one shape.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Polynomial2D_) :: obj
INTEGER(I4B) :: degree(3, 2)

CALL e%SetQuietMode(math%yes)

! p = 1 + 2x + 3x^2 y
degree(:, 1) = [0, 1, 2]
degree(:, 2) = [0, 0, 1]
CALL obj%Initiate(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], degree=degree, &
                  varname1="x", varname2="y")

! Test 1: p(2, 3) = 1 + 4 + 36 = 41
BLOCK
  CALL OK(ABS(obj%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 41.0_DFP) &
          .LT. tol, "p(2, 3)")
END BLOCK

! Test 2: p(0, 0) is the constant term
BLOCK
  CALL OK(ABS(obj%EvalScalar(x=0.0_DFP, y=0.0_DFP) - 1.0_DFP) &
          .LT. tol, "p(0, 0)")
END BLOCK

! Test 3: elemental call on arrays
BLOCK
  REAL(DFP) :: ans(3)
  ! p(-1, 2) = 1 - 2 + 6 = 5, p(1, -1) = 1 + 2 - 3 = 0
  ans = obj%EvalScalar(x=[2.0_DFP, -1.0_DFP, 1.0_DFP], &
                       y=[3.0_DFP, 2.0_DFP, -1.0_DFP])
  CALL OK(ALL(ABS(ans - [41.0_DFP, 5.0_DFP, 0.0_DFP]) .LT. tol), &
          "array of points")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
