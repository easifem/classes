!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetLeadingCoeffRatio method of JacobiSpace1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JacobiSpace1D_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Legendre space
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: k_3 / k_2 = (5/2) / (3/2) = 5/3
BLOCK
  REAL(DFP) :: ans
  ans = obj%GetLeadingCoeffRatio(n=2_I4B)
  CALL OK(ABS(ans - 5.0_DFP / 3.0_DFP) .LT. tol, &
          "GetLeadingCoeffRatio: k_3/k_2 = 5/3")
END BLOCK

! Test 2: the ratio equals the quotient of two GetLeadingCoeff calls
BLOCK
  REAL(DFP) :: ans, expect
  ans = obj%GetLeadingCoeffRatio(n=4_I4B)
  expect = obj%GetLeadingCoeff(n=5_I4B) / obj%GetLeadingCoeff(n=4_I4B)
  CALL OK(ABS(ans - expect) .LT. tol, &
          "GetLeadingCoeffRatio: matches GetLeadingCoeff")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
