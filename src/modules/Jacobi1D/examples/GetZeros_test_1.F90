!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetZeros method of JacobiSpace1D class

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

! Test 1: zeros of P3 are -sqrt(3/5), 0, sqrt(3/5)
BLOCK
  REAL(DFP) :: z(3), r
  r = SQRT(0.6_DFP)
  z = obj%GetZeros(n=3_I4B)
  CALL OK(ALL(ABS(z - [-r, 0.0_DFP, r]) .LT. tol), &
          "GetZeros: zeros of P3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
