!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Leading coefficient of a Legendre polynomial
!
! GetLeadingCoeff(n) returns the coefficient of x**n in P_n,
! k_n = (2n)! / (2**n (n!)**2).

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

! Test 1: small degrees
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeff(n=0_I4B) - 1.0_DFP) .LT. tol, &
          "k_0 is 1")
  CALL OK(ABS(obj%GetLeadingCoeff(n=3_I4B) - 2.5_DFP) .LT. tol, &
          "k_3 is 5/2")
END BLOCK

! Test 2: degree 10, k_10 = 184756 / 1024
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeff(n=10_I4B) - 180.42578125_DFP) &
          .LT. tol, "k_10 is 184756/1024")
END BLOCK

END PROGRAM main
