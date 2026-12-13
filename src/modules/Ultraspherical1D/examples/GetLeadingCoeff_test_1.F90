!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Leading coefficient with GetLeadingCoeff
!
! For lambda = 1 the polynomial of degree n has the leading
! coefficient 2**n, for example U(3) = 8 x**3 - 4 x.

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
obj = UltrasphericalSpace1D(lambda=1.0_DFP)

! Test 1: leading coefficients of degree 0, 1 and 3
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeff(0_I4B) - 1.0_DFP) .LT. tol, "k(0) = 1")
  CALL OK(ABS(obj%GetLeadingCoeff(1_I4B) - 2.0_DFP) .LT. tol, "k(1) = 2")
  CALL OK(ABS(obj%GetLeadingCoeff(3_I4B) - 8.0_DFP) .LT. tol, "k(3) = 8")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
