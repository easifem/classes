!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: BasisEvalGradientVector with monic polynomials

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
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP) :: coeff(0:n, 2), scale(0:n, 2), ans(3, n + 1)

CALL e%SetQuietMode(math%yes)

! Monic Legendre: P1 = x and P2 = x^2 - 1/3, so P1' = 1 and P2' = 2x
obj => Jacobi1D_Pointer(varname="x", n=n, alpha=0.0_DFP, &
                        beta=0.0_DFP, isMonic=math%yes)
CALL obj%GetCoeffScale(n=n + 1, coeff=coeff, scale=scale, &
                       isMonic=math%yes)

ans = obj%BasisEvalGradientVector(x=[-1.0_DFP, 0.5_DFP, 1.0_DFP], &
                                  coeff=coeff, scale=scale)

CALL OK(ALL(ABS(ans(1, :) - [0.0_DFP, 1.0_DFP, -2.0_DFP]) .LT. tol), &
        "BasisEvalGradientVector: monic, x = -1")
CALL OK(ALL(ABS(ans(2, :) - [0.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
        "BasisEvalGradientVector: monic, x = 0.5")
CALL OK(ALL(ABS(ans(3, :) - [0.0_DFP, 1.0_DFP, 2.0_DFP]) .LT. tol), &
        "BasisEvalGradientVector: monic, x = 1")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
