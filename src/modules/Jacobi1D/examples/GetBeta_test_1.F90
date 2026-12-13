!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetBeta method of JacobiSpace1D class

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

! Legendre space: alpha = beta = 0
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: beta_0 is the integral of the weight, 2
BLOCK
  REAL(DFP) :: ans
  ans = obj%GetBeta(n=0_I4B)
  CALL OK(ABS(ans - 2.0_DFP) .LT. tol, "GetBeta: beta_0 = 2")
END BLOCK

! Test 2: beta_n = n^2/(4n^2 - 1), so beta_2 = 4/15
BLOCK
  REAL(DFP) :: ans
  ans = obj%GetBeta(n=2_I4B)
  CALL OK(ABS(ans - 4.0_DFP / 15.0_DFP) .LT. tol, &
          "GetBeta: beta_2 = 4/15")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
