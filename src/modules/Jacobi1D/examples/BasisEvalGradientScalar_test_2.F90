!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: BasisEvalGradientScalar with monic and orthonormal polynomials

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Jacobi1D_Class, ONLY: Jacobi1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 2

CALL e%SetQuietMode(math%yes)

! Test 1: monic Legendre, P1 = x and P2 = x^2 - 1/3
! P1' = 1, P2' = 2x
BLOCK
  CLASS(Jacobi1D_), POINTER :: obj
  REAL(DFP) :: coeff(0:n, 2), scale(0:n, 2), ans(n + 1)

  obj => Jacobi1D_Pointer(varname="x", n=n, alpha=0.0_DFP, &
                          beta=0.0_DFP, isMonic=math%yes)
  CALL obj%GetCoeffScale(n=n + 1, coeff=coeff, scale=scale, &
                         isMonic=math%yes)

  ans = obj%BasisEvalGradientScalar(x=1.0_DFP, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(ans - [0.0_DFP, 1.0_DFP, 2.0_DFP]) .LT. tol), &
          "BasisEvalGradientScalar: monic, x = 1")

  ans = obj%BasisEvalGradientScalar(x=-1.0_DFP, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(ans - [0.0_DFP, 1.0_DFP, -2.0_DFP]) .LT. tol), &
          "BasisEvalGradientScalar: monic, x = -1")

  ans = obj%BasisEvalGradientScalar(x=0.5_DFP, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(ans - [0.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
          "BasisEvalGradientScalar: monic, x = 0.5")

  CALL obj%DEALLOCATE()
  DEALLOCATE (obj)
END BLOCK

! Test 2: orthonormal scaling of the recurrence, which starts from P0 = 1
! P1 = sqrt(3) x, P2 = sqrt(5) (3x^2 - 1)/2
! P1' = sqrt(3), P2' = 3 sqrt(5) x
BLOCK
  CLASS(Jacobi1D_), POINTER :: obj
  REAL(DFP) :: coeff(0:n, 2), scale(0:n, 2), ans(n + 1), s3, s5

  s3 = SQRT(3.0_DFP)
  s5 = SQRT(5.0_DFP)

  obj => Jacobi1D_Pointer(varname="x", n=n, alpha=0.0_DFP, &
                          beta=0.0_DFP, isOrthonormal=math%yes)
  CALL obj%GetCoeffScale(n=n + 1, coeff=coeff, scale=scale, &
                         isOrthonormal=math%yes)

  ans = obj%BasisEvalGradientScalar(x=1.0_DFP, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(ans - [0.0_DFP, s3, 3.0_DFP * s5]) .LT. tol), &
          "BasisEvalGradientScalar: orthonormal, x = 1")

  ans = obj%BasisEvalGradientScalar(x=-1.0_DFP, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(ans - [0.0_DFP, s3, -3.0_DFP * s5]) .LT. tol), &
          "BasisEvalGradientScalar: orthonormal, x = -1")

  ans = obj%BasisEvalGradientScalar(x=0.5_DFP, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(ans - [0.0_DFP, s3, 1.5_DFP * s5]) .LT. tol), &
          "BasisEvalGradientScalar: orthonormal, x = 0.5")

  CALL obj%DEALLOCATE()
  DEALLOCATE (obj)
END BLOCK

END PROGRAM main
