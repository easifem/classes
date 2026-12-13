!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct an ultraspherical space with UltrasphericalSpace1D
!
! The function UltrasphericalSpace1D(lambda) returns a space of
! ultraspherical polynomials with the parameter lambda. The test reads
! lambda back with GetParam.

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

! Test 1: lambda = 1 is stored
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=1.0_DFP)
  CALL OK(ABS(obj%GetParam() - 1.0_DFP) .LT. tol, "lambda is 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: lambda = 2.5 is stored
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=2.5_DFP)
  CALL OK(ABS(obj%GetParam() - 2.5_DFP) .LT. tol, "lambda is 2.5")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
