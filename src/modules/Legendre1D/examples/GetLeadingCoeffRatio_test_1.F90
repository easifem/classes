!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Ratio of consecutive leading coefficients
!
! GetLeadingCoeffRatio(n) returns k_{n+1} / k_n = (2n+1) / (n+1).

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

! Test 1: n = 0 and n = 2
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeffRatio(n=0_I4B) - 1.0_DFP) .LT. tol, &
          "k_1/k_0 is 1")
  CALL OK(ABS(obj%GetLeadingCoeffRatio(n=2_I4B) - 5.0_DFP / 3.0_DFP) &
          .LT. tol, "k_3/k_2 is 5/3")
END BLOCK

! Test 2: the ratio matches GetLeadingCoeff
BLOCK
  REAL(DFP) :: r

  r = obj%GetLeadingCoeff(n=5_I4B) / obj%GetLeadingCoeff(n=4_I4B)
  CALL OK(ABS(obj%GetLeadingCoeffRatio(n=4_I4B) - r) .LT. tol, &
          "ratio matches GetLeadingCoeff")
END BLOCK

END PROGRAM main
