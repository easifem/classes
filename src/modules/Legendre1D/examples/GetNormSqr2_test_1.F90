!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Squared norms of Legendre polynomials of degree 0 to n
!
! GetNormSqr2(n) returns ans(0:n) with ans(j) = 2 / (2j + 1).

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

! Test 1: degrees 0 to 3
BLOCK
  REAL(DFP) :: ans(0:3), expected(0:3)

  expected = [2.0_DFP, 2.0_DFP / 3.0_DFP, 0.4_DFP, 2.0_DFP / 7.0_DFP]
  ans = obj%GetNormSqr2(n=3_I4B)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "norms of P0 to P3")
END BLOCK

END PROGRAM main
