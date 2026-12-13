!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Monic recurrence coefficient alpha with GetAlpha
!
! The weight of the ultraspherical polynomials is even, so GetAlpha(n)
! is zero for every n.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(UltrasphericalSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = UltrasphericalSpace1D(lambda=1.5_DFP)

! Test 1: alpha is zero for n = 0, 1 and 5
BLOCK
  CALL OK(ABS(obj%GetAlpha(0_I4B)) .LT. tol, "alpha(0) is 0")
  CALL OK(ABS(obj%GetAlpha(1_I4B)) .LT. tol, "alpha(1) is 0")
  CALL OK(ABS(obj%GetAlpha(5_I4B)) .LT. tol, "alpha(5) is 0")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
