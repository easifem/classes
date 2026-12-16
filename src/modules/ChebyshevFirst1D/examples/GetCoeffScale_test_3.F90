!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: isOrthonormal gives polynomials of equal norm
!
! With isOrthonormal, P_0 = 1 and P_k = sqrt(2) T_k for k >= 1.
! The integral of P_i P_j / sqrt(1-x^2) on [-1, 1] is pi for i = j and
! 0 otherwise. So P_k / sqrt(pi) is an orthonormal family.
! The result is the same with and without isMonic.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_Pointer
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: scale without isMonic
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3
  TYPE(ChebyshevFirst1D_) :: obj
  REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2), s
  s = SQRT(2.0_DFP)
  CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale, &
                         isOrthonormal=.TRUE.)
  CALL OK(ALL(ABS(scale(:, 1) - [s, 2.0_DFP, 2.0_DFP]) .LT. tol), &
          "scale(:,1) = sqrt(2), 2, 2")
  CALL OK(ALL(ABS(scale(1:, 2) - [2.0_DFP * s, 4.0_DFP]) .LT. tol), &
          "scale(1:,2) = 2 sqrt(2), 4")
END BLOCK

! Test 2: norms and values without isMonic
CALL CheckFamily(isMonic=.FALSE._LGT, label="isOrthonormal")

! Test 3: norms and values with isMonic
CALL CheckFamily(isMonic=.TRUE._LGT, label="isMonic and isOrthonormal")

CONTAINS

SUBROUTINE CheckFamily(isMonic, label)
  LOGICAL(LGT), INTENT(IN) :: isMonic
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B), PARAMETER :: maxOrder = 3, nips = 5
  CLASS(ChebyshevFirst1D_), POINTER :: p
  REAL(DFP), ALLOCATABLE :: quad(:, :)
  REAL(DFP) :: vals(nips, 0:maxOrder), gram, x
  INTEGER(I4B) :: ii, jj
  LOGICAL(LGT) :: isNorm, isOrtho

  ! The Gauss rule with 5 points is exact up to degree 9
  p => ChebyshevFirst1D_Pointer(varname="x", n=nips)
  quad = p%GaussQuadrature()
  CALL p%DEALLOCATE()
  DEALLOCATE (p)

  DO jj = 0, maxOrder
    p => ChebyshevFirst1D_Pointer(varname="x", n=jj, isMonic=isMonic, &
                                  isOrthonormal=.TRUE.)
    DO ii = 1, nips
      vals(ii, jj) = p%Eval(quad(ii, 1))
    END DO

    ! P_2(0.3) = sqrt(2) T_2(0.3)
    IF (jj .EQ. 2) THEN
      x = 0.3_DFP
      CALL OK(ABS(p%Eval(x) - SQRT(2.0_DFP) * (2.0_DFP * x**2 &
                                               - 1.0_DFP)) .LT. tol, &
              label//": P_2 = sqrt(2) T_2")
    END IF

    CALL p%DEALLOCATE()
    DEALLOCATE (p)
  END DO

  isNorm = .TRUE.
  isOrtho = .TRUE.
  DO jj = 0, maxOrder
    DO ii = 0, maxOrder
      gram = SUM(quad(:, 2) * vals(:, ii) * vals(:, jj))
      IF (ii .EQ. jj) THEN
        isNorm = isNorm .AND. ABS(gram - pi) .LT. tol
      ELSE
        isOrtho = isOrtho .AND. ABS(gram) .LT. tol
      END IF
    END DO
  END DO

  CALL OK(isNorm, label//": every squared norm is pi")
  CALL OK(isOrtho, label//": the polynomials are orthogonal")
END SUBROUTINE CheckFamily

END PROGRAM main
