!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 1D Lagrange polynomial from its points
!
! obj%Initiate(i, x, varname) makes the i-th Lagrange polynomial of the
! points x. Its order is SIZE(x) - 1. The polynomial is 1 at x(i) and
! 0 at the other points. With x = [-1, 0, 1] and i = 1 it is
! 0.5 x^2 - 0.5 x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
TYPE(Lagrange1D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(i=1_I4B, x=x, varname="x")

! Test 1: the polynomial is 1 at x(1) and 0 at x(2), x(3)
BLOCK
  CALL OK(ABS(obj%EvalScalar(x(1)) - 1.0_DFP) .LT. tol, "L1(x1) = 1")
  CALL OK(ABS(obj%EvalScalar(x(2))) .LT. tol, "L1(x2) = 0")
  CALL OK(ABS(obj%EvalScalar(x(3))) .LT. tol, "L1(x3) = 0")
END BLOCK

! Test 2: value between the points, L1(0.5) = -0.125
BLOCK
  CALL OK(ABS(obj%EvalScalar(0.5_DFP) + 0.125_DFP) .LT. tol, &
          "L1(0.5) = -0.125")
END BLOCK

! Test 3: degrees, coefficients, order and variable name
BLOCK
  REAL(DFP), ALLOCATABLE :: coeff(:)
  INTEGER(I4B), ALLOCATABLE :: degree(:)

  degree = obj%GetDegree()
  coeff = obj%GetCoeff()
  CALL OK(ALL(degree .EQ. [0, 1, 2]), "degrees are 0, 1, 2")
  CALL OK(SIZE(coeff) .EQ. 3, "three coefficients")
  CALL OK(ALL(ABS(coeff - [0.0_DFP, -0.5_DFP, 0.5_DFP]) .LT. tol), &
          "coefficients are 0, -0.5, 0.5")
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is 2")
  CALL OK(obj%varname%chars() .EQ. "x", "varname is x")
END BLOCK

! Test 4: Initiate again with i = 2 gives 1 - x^2
BLOCK
  CALL obj%Initiate(i=2_I4B, x=x, varname="t")
  CALL OK(ABS(obj%EvalScalar(x(2)) - 1.0_DFP) .LT. tol, "L2(x2) = 1")
  CALL OK(ABS(obj%EvalScalar(x(1))) .LT. tol, "L2(x1) = 0")
  CALL OK(ABS(obj%EvalScalar(0.5_DFP) - 0.75_DFP) .LT. tol, &
          "L2(0.5) = 0.75")
  CALL OK(obj%varname%chars() .EQ. "t", "varname is t")
END BLOCK

! Test 5: two points give a linear polynomial
BLOCK
  TYPE(Lagrange1D_) :: lin

  CALL lin%Initiate(i=2_I4B, x=[0.0_DFP, 2.0_DFP], varname="x")
  CALL OK(lin%GetOrder() .EQ. 1_I4B, "two points: order is 1")
  CALL OK(ABS(lin%EvalScalar(1.0_DFP) - 0.5_DFP) .LT. tol, &
          "two points: L2(1) = 0.5")
  CALL lin%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
