!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetCoeffScale method of Jacobi1D class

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

CALL e%SetQuietMode(math%yes)

! Legendre polynomials: alpha = beta = 0
obj => Jacobi1D_Pointer(varname="x", n=n, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: default scaling gives the standard Legendre recurrence
! P_{k+1} = (2k+1)/(k+1) x P_k - k/(k+1) P_{k-1}
BLOCK
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(scale(:, 1) - [1.0_DFP, 1.5_DFP, 5.0_DFP / 3.0_DFP]) &
              .LT. tol), "GetCoeffScale: standard scale(:,1)")
  ! beta_k * scale(k,2) = k/(k+1)
  CALL OK(ABS(coeff(1, 2) * scale(1, 2) - 0.5_DFP) .LT. tol, &
          "GetCoeffScale: standard k=1 term")
  CALL OK(ABS(coeff(2, 2) * scale(2, 2) - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "GetCoeffScale: standard k=2 term")
END BLOCK

! Test 2: monic scaling sets scale(:,1) to 1
BLOCK
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale, &
                         isMonic=.TRUE.)
  CALL OK(ALL(ABS(scale(:, 1) - 1.0_DFP) .LT. tol), &
          "GetCoeffScale: monic scale(:,1) = 1")
  CALL OK(ALL(ABS(scale(1:, 2) - 1.0_DFP) .LT. tol), &
          "GetCoeffScale: monic scale(1:,2) = 1")
END BLOCK

! Test 3: orthonormal scaling, scale(k,1) = 1/sqrt(beta_{k+1})
BLOCK
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2), betak(3)
  betak = [1.0_DFP / 3.0_DFP, 4.0_DFP / 15.0_DFP, 9.0_DFP / 35.0_DFP]
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale, &
                         isOrthonormal=.TRUE.)
  CALL OK(ALL(ABS(scale(:, 1) - 1.0_DFP / SQRT(betak)) .LT. tol), &
          "GetCoeffScale: orthonormal scale(:,1)")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
