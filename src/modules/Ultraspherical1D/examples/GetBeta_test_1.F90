!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monic recurrence coefficient beta with GetBeta
!
! For lambda = 1, beta(0) is the integral of the weight sqrt(1-x^2),
! which is pi/2. For n >= 1, beta(n) is 1/4.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: beta(0) is pi/2
BLOCK
  CALL OK(ABS(obj%GetBeta(0_I4B) - pi / 2.0_DFP) .LT. tol, &
          "beta(0) is pi/2")
END BLOCK

! Test 2: beta(1) and beta(4) are 1/4
BLOCK
  CALL OK(ABS(obj%GetBeta(1_I4B) - 0.25_DFP) .LT. tol, "beta(1) is 1/4")
  CALL OK(ABS(obj%GetBeta(4_I4B) - 0.25_DFP) .LT. tol, "beta(4) is 1/4")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
