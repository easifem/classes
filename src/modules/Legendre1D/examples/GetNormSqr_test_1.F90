!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Squared norm of a Legendre polynomial
!
! GetNormSqr(n) returns the integral of P_n**2 over [-1, 1],
! which is 2 / (2n + 1).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LegendreSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = LegendreSpace1D()

! Test 1: degrees 0 and 3
BLOCK
  CALL OK(ABS(obj%GetNormSqr(n=0_I4B) - 2.0_DFP) .LT. tol, &
          "norm of P0 is 2")
  CALL OK(ABS(obj%GetNormSqr(n=3_I4B) - 2.0_DFP / 7.0_DFP) .LT. tol, &
          "norm of P3 is 2/7")
END BLOCK

END PROGRAM main
