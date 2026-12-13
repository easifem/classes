!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read lambda with GetParam
!
! GetParam returns the parameter lambda of the space. A default space
! has lambda = 0.5, which gives the Legendre polynomials.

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

! Test 1: a default space has lambda = 0.5
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  CALL OK(ABS(obj%GetParam() - 0.5_DFP) .LT. tol, "default lambda")
END BLOCK

! Test 2: GetParam returns the lambda of the constructor
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=0.75_DFP)
  CALL OK(ABS(obj%GetParam() - 0.75_DFP) .LT. tol, "lambda is 0.75")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
