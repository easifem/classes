!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetAlpha method of JacobiSpace1D class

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

! alpha = 1, beta = 0
obj = JacobiSpace1D(alpha=1.0_DFP, beta=0.0_DFP)

! Test 1: alpha_0 = (beta - alpha)/(alpha + beta + 2) = -1/3
BLOCK
  REAL(DFP) :: ans
  ans = obj%GetAlpha(n=0_I4B)
  CALL OK(ABS(ans + 1.0_DFP / 3.0_DFP) .LT. tol, &
          "GetAlpha: alpha_0 = -1/3")
END BLOCK

! Test 2: alpha_1 = (beta^2 - alpha^2)/((2+a+b)(4+a+b)) = -1/15
BLOCK
  REAL(DFP) :: ans
  ans = obj%GetAlpha(n=1_I4B)
  CALL OK(ABS(ans + 1.0_DFP / 15.0_DFP) .LT. tol, &
          "GetAlpha: alpha_1 = -1/15")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
