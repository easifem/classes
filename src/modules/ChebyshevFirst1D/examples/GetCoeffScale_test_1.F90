!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Recurrence and scale coefficients for Initiate
!
! GetCoeffScale fills coeff and scale for orders 0 to n-1.
! The recurrence of Initiate is
! P_{k+1} = (x - coeff(k,1)) scale(k,1) P_k
!           - coeff(k,2) scale(k,2) P_{k-1}.
!
! - Default: the standard T_n, T_{k+1} = 2x T_k - T_{k-1}, T_1 = x.
! - isMonic: the monic polynomials, all scales are 1.
! - isMonic and isOrthonormal: scale(k,1) = 1/sqrt(beta_{k+1}) and
!   scale(k,2) = 1/sqrt(beta_k beta_{k+1}).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 3
TYPE(ChebyshevFirst1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default scaling gives T_{k+1} = 2x T_k - T_{k-1}
BLOCK
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
  CALL OK(ALL(ABS(coeff(:, 1)) .LT. tol), "default: alpha = 0")
  CALL OK(ALL(ABS(scale(:, 1) - [1.0_DFP, 2.0_DFP, 2.0_DFP]) .LT. tol), &
          "default: scale(:,1) = 1, 2, 2")
  ! beta_k * scale(k,2) = 1 for k >= 1
  CALL OK(ALL(ABS(coeff(1:, 2) * scale(1:, 2) - 1.0_DFP) .LT. tol), &
          "default: beta_k scale(k,2) = 1")
END BLOCK

! Test 2: the default coefficients build T_3 with Initiate
BLOCK
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2), x
  x = 0.5_DFP
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
  CALL obj%Initiate(varname="x", n=n, coeff=coeff, scale=scale)
  CALL OK(ABS(obj%Eval(x) - (4.0_DFP * x**3 - 3.0_DFP * x)) .LT. tol, &
          "default: T_3(0.5) = -1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: monic scaling sets all scales to 1
BLOCK
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale, isMonic=.TRUE.)
  CALL OK(ALL(ABS(scale - 1.0_DFP) .LT. tol), "monic: scale = 1")
  CALL OK(ALL(ABS(coeff(:, 2) - [pi, 0.5_DFP, 0.25_DFP]) .LT. tol), &
          "monic: beta = pi, 1/2, 1/4")
END BLOCK

! Test 4: monic and orthonormal scaling
BLOCK
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2), beta(0:n)
  beta = [pi, 0.5_DFP, 0.25_DFP, 0.25_DFP]
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale, &
                         isMonic=.TRUE., isOrthonormal=.TRUE.)
  CALL OK(ALL(ABS(scale(:, 1) - 1.0_DFP / SQRT(beta(1:n))) .LT. tol), &
          "orthonormal: scale(k,1) = 1/sqrt(beta_{k+1})")
  CALL OK(ALL(ABS(scale(:, 2) - 1.0_DFP / &
                  SQRT(beta(0:n - 1) * beta(1:n))) .LT. tol), &
          "orthonormal: scale(k,2) = 1/sqrt(beta_k beta_{k+1})")
END BLOCK

END PROGRAM main
