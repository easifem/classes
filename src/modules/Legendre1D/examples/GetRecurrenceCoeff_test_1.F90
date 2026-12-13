!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Recurrence coefficients of monic Legendre polynomials
!
! GetRecurrenceCoeff(n) returns ans(0:n-1, 2). Column 1 holds alpha,
! which is zero. Column 2 holds beta: beta_0 = 2 and
! beta_j = j**2 / (4 j**2 - 1).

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

! Test 1: three coefficients
BLOCK
  REAL(DFP) :: ans(0:2, 2), beta(0:2)

  beta = [2.0_DFP, 1.0_DFP / 3.0_DFP, 4.0_DFP / 15.0_DFP]
  ans = obj%GetRecurrenceCoeff(n=3_I4B)
  CALL OK(ALL(ABS(ans(:, 1)) .LT. tol), "alpha is zero")
  CALL OK(ALL(ABS(ans(:, 2) - beta) .LT. tol), "beta values")
END BLOCK

END PROGRAM main
