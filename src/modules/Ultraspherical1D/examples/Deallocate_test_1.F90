!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset an ultraspherical space with Deallocate
!
! Deallocate resets lambda to its default value 0.5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: lambda goes back to 0.5
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=3.0_DFP)
  CALL obj%DEALLOCATE()
  CALL OK(ABS(obj%GetParam() - 0.5_DFP) .LT. tol, "lambda is 0.5")
END BLOCK

END PROGRAM main
