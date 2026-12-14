!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNormSqrRatio method of JacobiSpace1D class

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

! Legendre space: h_n = 2/(2n+1)
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: h_2 / h_1 = (2/5) / (2/3) = 3/5
BLOCK
  REAL(DFP) :: ans
  ans = obj%GetNormSqrRatio(n=1_I4B)
  CALL OK(ABS(ans - 0.6_DFP) .LT. tol, "GetNormSqrRatio: h_2/h_1 = 3/5")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
