!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Recurrence coefficients of standard Legendre polynomials
!
! GetRecurrenceCoeff2(n) returns ans(0:n-1, 3) for the recurrence
! P_{j+1} = (a_j x + b_j) P_j - c_j P_{j-1}, with
! a_j = (2j+1)/(j+1), b_j = 0 and c_j = j/(j+1).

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
  REAL(DFP) :: ans(0:2, 3), a(0:2), c(0:2)

  a = [1.0_DFP, 1.5_DFP, 5.0_DFP / 3.0_DFP]
  c = [0.0_DFP, 0.5_DFP, 2.0_DFP / 3.0_DFP]
  ans = obj%GetRecurrenceCoeff2(n=3_I4B)
  CALL OK(ALL(ABS(ans(:, 1) - a) .LT. tol), "a values")
  CALL OK(ALL(ABS(ans(:, 2)) .LT. tol), "b is zero")
  CALL OK(ALL(ABS(ans(:, 3) - c) .LT. tol), "c values")
END BLOCK

END PROGRAM main
