!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Zeros of an ultraspherical polynomial with GetZeros
!
! For lambda = 1, the polynomial U(3) = 8x^3 - 4x has the zeros
! -sqrt(2)/2, 0 and sqrt(2)/2. GetZeros returns them in increasing
! order.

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

! Test 1: three zeros of degree 3
BLOCK
  REAL(DFP) :: z(3), expected(3)

  expected = [-SQRT(2.0_DFP) / 2.0_DFP, 0.0_DFP, SQRT(2.0_DFP) / 2.0_DFP]
  z = obj%GetZeros(3_I4B)
  CALL OK(ALL(ABS(z - expected) .LT. tol), "zeros of U(3)")
END BLOCK

! Test 2: one zero of degree 1 is x = 0
BLOCK
  REAL(DFP) :: z(1)

  z = obj%GetZeros(1_I4B)
  CALL OK(ABS(z(1)) .LT. tol, "zero of U(1)")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
