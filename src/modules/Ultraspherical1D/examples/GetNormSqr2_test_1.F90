!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Squared norms of degree 0 to n with GetNormSqr2
!
! GetNormSqr2(n) returns the squared norms h(0), ..., h(n). For
! lambda = 0.5 (Legendre) they are 2/(2j+1).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=0.5_DFP)

! Test 1: Legendre norms for n = 3
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3
  REAL(DFP) :: ans(0:n), expected(0:n)

  expected = [2.0_DFP, 2.0_DFP / 3.0_DFP, 0.4_DFP, 2.0_DFP / 7.0_DFP]
  ans = obj%GetNormSqr2(n)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "h(j) = 2/(2j+1)")
END BLOCK

! Test 2: each entry agrees with GetNormSqr
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: ans(0:n)
  INTEGER(I4B) :: j
  LOGICAL :: isok

  ans = obj%GetNormSqr2(n)
  isok = .TRUE.
  DO j = 0, n
    isok = isok .AND. ABS(ans(j) - obj%GetNormSqr(j)) .LT. tol
  END DO
  CALL OK(isok, "agrees with GetNormSqr")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
