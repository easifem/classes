!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: GetCoeffScale with n = 0, and the polynomial of order 0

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
REAL(DFP), PARAMETER :: unset = -99.0_DFP
INTEGER(I4B), PARAMETER :: n = 0
REAL(DFP) :: coeff(2, 2), scale(2, 2)

CALL e%SetQuietMode(math%yes)

! Legendre polynomial of order 0
obj => Jacobi1D_Pointer(varname="x", n=n, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: coeff(1:n, :) and scale(1:n, :) have no rows, so the routine
! must not write to the arrays behind them
BLOCK
  coeff = unset
  scale = unset
  CALL obj%GetCoeffScale(n=n, coeff=coeff(1:n, :), scale=scale(1:n, :))
  CALL OK(ALL(ABS(coeff - unset) .LT. tol), &
          "GetCoeffScale: n = 0 leaves coeff unchanged")
  CALL OK(ALL(ABS(scale - unset) .LT. tol), &
          "GetCoeffScale: n = 0 leaves scale unchanged")
END BLOCK

! Test 2: the same with orthonormal scaling
BLOCK
  coeff = unset
  scale = unset
  CALL obj%GetCoeffScale(n=n, coeff=coeff(1:n, :), scale=scale(1:n, :), &
                         isOrthonormal=math%yes)
  CALL OK(ALL(ABS(scale - unset) .LT. tol), &
          "GetCoeffScale: orthonormal, n = 0 leaves scale unchanged")
END BLOCK

! Test 3: the constructor calls GetCoeffScale with n = 0, and P0 = 1
CALL OK(obj%GetOrder() .EQ. n, "Jacobi1D_Pointer: order 0")
CALL OK(ABS(obj%Eval(0.5_DFP) - 1.0_DFP) .LT. tol, &
        "Jacobi1D_Pointer: order 0, P0 = 1")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
