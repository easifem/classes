!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNormSqr2 method of JacobiSpace1D class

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

! Test 1: squared norms of degrees 0, 1, 2 are 2, 2/3, 2/5
BLOCK
  REAL(DFP) :: ans(0:2)
  ans = obj%GetNormSqr2(n=2_I4B)
  CALL OK(ALL(ABS(ans - [2.0_DFP, 2.0_DFP / 3.0_DFP, 0.4_DFP]) &
              .LT. tol), "GetNormSqr2: [2, 2/3, 2/5]")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
