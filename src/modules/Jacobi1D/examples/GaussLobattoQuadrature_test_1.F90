!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GaussLobattoQuadrature method of Jacobi1D class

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

! Legendre polynomial of order 1: the rule has 1 + 2 = 3 points
obj => Jacobi1D_Pointer(varname="x", n=1_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: points -1, 0, 1 and weights 1/3, 4/3, 1/3
BLOCK
  REAL(DFP), ALLOCATABLE :: quad(:, :)
  REAL(DFP) :: w(3)
  w = [1.0_DFP, 4.0_DFP, 1.0_DFP] / 3.0_DFP
  quad = obj%GaussLobattoQuadrature()
  CALL OK(SIZE(quad, 1) .EQ. 3, "GaussLobattoQuadrature: 3 points")
  CALL OK(ALL(ABS(quad(:, 1) - [-1.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
          "GaussLobattoQuadrature: points")
  CALL OK(ALL(ABS(quad(:, 2) - w) .LT. tol), &
          "GaussLobattoQuadrature: weights")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
