!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNormSqr method of JacobiSpace1D class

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

! Test 1: h_0 = 2
BLOCK
  CALL OK(ABS(obj%GetNormSqr(n=0_I4B) - 2.0_DFP) .LT. tol, &
          "GetNormSqr: h_0 = 2")
END BLOCK

! Test 2: h_2 = 2/5
BLOCK
  CALL OK(ABS(obj%GetNormSqr(n=2_I4B) - 0.4_DFP) .LT. tol, &
          "GetNormSqr: h_2 = 2/5")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
