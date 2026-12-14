!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Coefficient beta of the monic Legendre recurrence
!
! GetBeta(n) returns beta_n: beta_0 = 2 and
! beta_n = n**2 / (4 n**2 - 1) for n >= 1.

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

! Test 1: beta_0 is the integral of the weight
BLOCK
  CALL OK(ABS(obj%GetBeta(n=0_I4B) - 2.0_DFP) .LT. tol, "beta_0 is 2")
END BLOCK

! Test 2: beta_2 = 4/15
BLOCK
  CALL OK(ABS(obj%GetBeta(n=2_I4B) - 4.0_DFP / 15.0_DFP) .LT. tol, &
          "beta_2 is 4/15")
END BLOCK

END PROGRAM main
