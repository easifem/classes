!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Ratio of leading coefficients with GetLeadingCoeffRatio
!
! GetLeadingCoeffRatio(n) returns k(n+1)/k(n) = 2(n+lambda)/(n+1).
! For lambda = 1 it is 2 for every n. For lambda = 0.5 and n = 1 it
! is 1.5.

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

! Test 1: lambda = 1 gives the ratio 2
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=1.0_DFP)
  CALL OK(ABS(obj%GetLeadingCoeffRatio(0_I4B) - 2.0_DFP) .LT. tol, &
          "ratio(0) = 2")
  CALL OK(ABS(obj%GetLeadingCoeffRatio(3_I4B) - 2.0_DFP) .LT. tol, &
          "ratio(3) = 2")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: lambda = 0.5 and n = 1 give the ratio 1.5
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=0.5_DFP)
  CALL OK(ABS(obj%GetLeadingCoeffRatio(1_I4B) - 1.5_DFP) .LT. tol, &
          "ratio(1) = 1.5")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
