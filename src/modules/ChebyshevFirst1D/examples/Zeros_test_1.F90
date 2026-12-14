!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Zeros of the Chebyshev polynomial T_n
!
! Zeros returns the n zeros of T_n in increasing order:
! x_i = -cos((2i - 1) pi / (2n)), i = 1, ..., n.
! For T_3 they are -sqrt(3)/2, 0 and sqrt(3)/2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 3
TYPE(ChebyshevFirst1D_) :: obj
REAL(DFP) :: coeff(0:n - 1, 2), scale(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%GetCoeffScale(n=n, coeff=coeff, scale=scale)
CALL obj%Initiate(varname="x", n=n, coeff=coeff, scale=scale)

! Test 1: values of the zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: z(:)
  REAL(DFP) :: r
  r = SQRT(3.0_DFP) / 2.0_DFP
  z = obj%Zeros()
  CALL OK(SIZE(z) .EQ. n, "three zeros")
  CALL OK(ALL(ABS(z - [-r, 0.0_DFP, r]) .LT. tol), &
          "zeros are -sqrt(3)/2, 0, sqrt(3)/2")
END BLOCK

! Test 2: T_3 vanishes at the zeros
BLOCK
  REAL(DFP), ALLOCATABLE :: z(:)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  z = obj%Zeros()
  isok = .TRUE.
  DO ii = 1, SIZE(z)
    isok = isok .AND. ABS(obj%Eval(z(ii))) .LT. tol
  END DO
  CALL OK(isok, "T_3(z) = 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
