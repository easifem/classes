!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GaussQuadrature method of Jacobi1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Jacobi1D_Class, ONLY: Jacobi1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(Jacobi1D_), POINTER :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Legendre polynomial of order 2
obj => Jacobi1D_Pointer(varname="x", n=2_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: 2-point Gauss-Legendre rule
! points +-1/sqrt(3), weights 1
BLOCK
  REAL(DFP), ALLOCATABLE :: quad(:, :)
  REAL(DFP) :: r
  r = 1.0_DFP / SQRT(3.0_DFP)
  quad = obj%GaussQuadrature()
  CALL OK(SIZE(quad, 1) .EQ. 2, "GaussQuadrature: 2 points")
  CALL OK(ALL(ABS(quad(:, 1) - [-r, r]) .LT. tol), &
          "GaussQuadrature: points")
  CALL OK(ALL(ABS(quad(:, 2) - 1.0_DFP) .LT. tol), &
          "GaussQuadrature: weights")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
