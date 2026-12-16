!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a 2D Lagrange polynomial from the points
!
! obj%Initiate1(i, xij, order, varname1, varname2, elemType) sets obj to
! the i-th Lagrange polynomial of the points xij. On the triangle (0,0),
! (1,0), (0,1) of order 1 the polynomials are 1 - x - y, x and y.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 3)
TYPE(Lagrange2D_) :: obj

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])

! Test 1: the first polynomial of the triangle is 1 - x - y
BLOCK
  CALL obj%Initiate1(i=1_I4B, xij=xij, order=1_I4B, varname1="x", &
                     varname2="y", elemType=Triangle)
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 0.0_DFP) - 1.0_DFP) .LT. tol, &
          "L1(0, 0) = 1")
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP) - 0.5_DFP) .LT. tol, &
          "L1(0.2, 0.3) = 0.5")
END BLOCK

! Test 2: a second call replaces the polynomial, L2 = x
BLOCK
  CALL obj%Initiate1(i=2_I4B, xij=xij, order=1_I4B, varname1="x", &
                     varname2="y", elemType=Triangle)
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP) - 0.2_DFP) .LT. tol, &
          "L2(0.2, 0.3) = 0.2")
END BLOCK

! Test 3: bilinear polynomial on the quadrangle [-1, 1]^2
BLOCK
  REAL(DFP) :: qij(2, 4)

  qij = RESHAPE([-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                 1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])
  CALL obj%Initiate1(i=3_I4B, xij=qij, order=1_I4B, varname1="x", &
                     varname2="y", elemType=Quadrangle)
  CALL OK(ABS(obj%EvalScalar(1.0_DFP, 1.0_DFP) - 1.0_DFP) .LT. tol, &
          "quadrangle: L3(1, 1) = 1")
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 0.0_DFP) - 0.25_DFP) .LT. tol, &
          "quadrangle: L3(0, 0) = 0.25")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
