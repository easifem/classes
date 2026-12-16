!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate 2D Lagrange polynomials from an LU decomposition
!
! obj%Initiate3(i, v, ipiv, order, varname1, varname2, elemType) sets obj
! to the i-th Lagrange polynomial. v and ipiv come from GetLU of the
! Vandermonde matrix, and serve for all polynomials of the points. On the
! triangle (0,0), (1,0), (0,1) of order 1 these are 1 - x - y, x and y.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 3)
REAL(DFP), ALLOCATABLE :: v(:, :)
INTEGER(I4B) :: ipiv(3), info
TYPE(Lagrange2D_) :: obj

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])
v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Triangle)
CALL GetLU(A=v, IPIV=ipiv, info=info)

! Test 1: one LU decomposition gives all three polynomials
BLOCK
  REAL(DFP), PARAMETER :: expected(3) = [0.5_DFP, 0.2_DFP, 0.3_DFP]
  CHARACTER(*), PARAMETER :: labels(3) = &
    ["L1(0.2, 0.3) = 0.5", "L2(0.2, 0.3) = 0.2", "L3(0.2, 0.3) = 0.3"]
  INTEGER(I4B) :: ii
  REAL(DFP) :: val

  DO ii = 1, 3
    CALL obj%Initiate3(i=ii, v=v, ipiv=ipiv, order=1_I4B, varname1="x", &
                       varname2="y", elemType=Triangle)
    val = obj%EvalScalar(0.2_DFP, 0.3_DFP)
    CALL OK(ABS(val - expected(ii)) .LT. tol, labels(ii))
  END DO
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
