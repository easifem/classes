!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Ratio of consecutive squared norms
!
! GetNormSqrRatio(n) returns h_{n+1} / h_n = (2n + 1) / (2n + 3).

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

! Test 1: n = 1 gives 3/5
BLOCK
  CALL OK(ABS(obj%GetNormSqrRatio(n=1_I4B) - 0.6_DFP) .LT. tol, &
          "h_2/h_1 is 3/5")
END BLOCK

! Test 2: the ratio matches GetNormSqr
BLOCK
  REAL(DFP) :: r

  r = obj%GetNormSqr(n=4_I4B) / obj%GetNormSqr(n=3_I4B)
  CALL OK(ABS(obj%GetNormSqrRatio(n=3_I4B) - r) .LT. tol, &
          "ratio matches GetNormSqr")
END BLOCK

END PROGRAM main
