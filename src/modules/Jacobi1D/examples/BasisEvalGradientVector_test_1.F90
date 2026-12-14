!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing BasisEvalGradientVector method of Jacobi1D class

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
INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP) :: coeff(0:n, 2), scale(0:n, 2)

CALL e%SetQuietMode(math%yes)

! Legendre polynomials up to order 3
obj => Jacobi1D_Pointer(varname="x", n=n, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! The method reads coeff(0:n, 2), so get n+1 rows of coefficients
CALL obj%GetCoeffScale(n=n + 1, coeff=coeff, scale=scale)

! Test 1: two points inside the interval
! P0' = 0, P1' = 1, P2' = 3x, P3' = (15x^2 - 3)/2
BLOCK
  REAL(DFP) :: ans(2, n + 1)
  ans = obj%BasisEvalGradientVector(x=[-0.5_DFP, 0.5_DFP], &
                                    coeff=coeff, scale=scale, n=n)
  CALL OK(ALL(ABS(ans(1, :) - [0.0_DFP, 1.0_DFP, -1.5_DFP, 0.375_DFP]) &
              .LT. tol), "BasisEvalGradientVector: x = -0.5")
  CALL OK(ALL(ABS(ans(2, :) - [0.0_DFP, 1.0_DFP, 1.5_DFP, 0.375_DFP]) &
              .LT. tol), "BasisEvalGradientVector: x = 0.5")
END BLOCK

! Test 2: one point inside and one end point
BLOCK
  REAL(DFP) :: ans(2, n + 1)
  ans = obj%BasisEvalGradientVector(x=[0.5_DFP, 1.0_DFP], &
                                    coeff=coeff, scale=scale, n=n)
  CALL OK(ALL(ABS(ans(1, :) - [0.0_DFP, 1.0_DFP, 1.5_DFP, 0.375_DFP]) &
              .LT. tol), "BasisEvalGradientVector: x = 0.5 with end point")
  CALL OK(ALL(ABS(ans(2, :) - [0.0_DFP, 1.0_DFP, 3.0_DFP, 6.0_DFP]) &
              .LT. tol), "BasisEvalGradientVector: x = 1")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
