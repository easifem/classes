!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Coefficient alpha of the monic Legendre recurrence
!
! GetAlpha(n) returns alpha_n, which is zero for every n.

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

! Test 1: alpha is zero
BLOCK
  CALL OK(ABS(obj%GetAlpha(n=0_I4B)) .LT. tol, "alpha_0 is 0")
  CALL OK(ABS(obj%GetAlpha(n=4_I4B)) .LT. tol, "alpha_4 is 0")
END BLOCK

END PROGRAM main
