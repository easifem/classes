!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Ratio of squared norms with GetNormSqrRatio
!
! GetNormSqrRatio(n) returns h(n+1)/h(n). For lambda = 1 it is 1. For
! lambda = 0.5 (Legendre) and n = 1 it is (2/5)/(2/3) = 0.6.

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

CALL e%SetQuietMode(math%yes)

! Test 1: lambda = 1 gives the ratio 1
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=1.0_DFP)
  CALL OK(ABS(obj%GetNormSqrRatio(2_I4B) - 1.0_DFP) .LT. tol, &
          "ratio(2) = 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: lambda = 0.5 and n = 1 give the ratio 0.6
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=0.5_DFP)
  CALL OK(ABS(obj%GetNormSqrRatio(1_I4B) - 0.6_DFP) .LT. tol, &
          "ratio(1) = 0.6")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
