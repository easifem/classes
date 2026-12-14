!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GaussRadauQuadrature method of Jacobi1D class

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

! Legendre polynomial of order 1: the rule has 1 + 1 = 2 points
obj => Jacobi1D_Pointer(varname="x", n=1_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: left Radau rule, points -1 and 1/3, weights 1/2 and 3/2
BLOCK
  REAL(DFP), ALLOCATABLE :: quad(:, :)
  quad = obj%GaussRadauQuadrature(a=-1.0_DFP)
  CALL OK(SIZE(quad, 1) .EQ. 2, "GaussRadauQuadrature: 2 points")
  CALL OK(ALL(ABS(quad(:, 1) - [-1.0_DFP, 1.0_DFP / 3.0_DFP]) .LT. tol), &
          "GaussRadauQuadrature: left points")
  CALL OK(ALL(ABS(quad(:, 2) - [0.5_DFP, 1.5_DFP]) .LT. tol), &
          "GaussRadauQuadrature: left weights")
END BLOCK

! Test 2: right Radau rule, points -1/3 and 1, weights 3/2 and 1/2
BLOCK
  REAL(DFP), ALLOCATABLE :: quad(:, :)
  quad = obj%GaussRadauQuadrature(a=1.0_DFP)
  CALL OK(ALL(ABS(quad(:, 1) - [-1.0_DFP / 3.0_DFP, 1.0_DFP]) .LT. tol), &
          "GaussRadauQuadrature: right points")
  CALL OK(ALL(ABS(quad(:, 2) - [1.5_DFP, 0.5_DFP]) .LT. tol), &
          "GaussRadauQuadrature: right weights")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
