!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Zeros of a Legendre polynomial
!
! GetZeros(n) returns the n zeros of P_n.
! The zeros of P_3 = (5x**3 - 3x)/2 are 0 and +-sqrt(3/5).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LegendreSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = LegendreSpace1D()

! Test 1: zeros of P_3
BLOCK
  REAL(DFP) :: z(3), r

  r = SQRT(0.6_DFP)
  z = obj%GetZeros(n=3_I4B)
  CALL OK(ALL(ABS(5.0_DFP * z**3 - 3.0_DFP * z) .LT. tol), &
          "P3 vanishes at the zeros")
  CALL OK(ABS(MAXVAL(z) - r) .LT. tol, "largest zero is sqrt(3/5)")
  CALL OK(ABS(MINVAL(z) + r) .LT. tol, "smallest zero is -sqrt(3/5)")
  CALL OK(MINVAL(ABS(z)) .LT. tol, "zero is a zero")
END BLOCK

END PROGRAM main
