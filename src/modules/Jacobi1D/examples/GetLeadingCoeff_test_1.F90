!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetLeadingCoeff method of JacobiSpace1D class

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

! Legendre space: k_n = (2n)! / (2^n (n!)^2)
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: k_0 = 1
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeff(n=0_I4B) - 1.0_DFP) .LT. tol, &
          "GetLeadingCoeff: k_0 = 1")
END BLOCK

! Test 2: k_2 = 3/2 and k_3 = 5/2
BLOCK
  CALL OK(ABS(obj%GetLeadingCoeff(n=2_I4B) - 1.5_DFP) .LT. tol, &
          "GetLeadingCoeff: k_2 = 3/2")
  CALL OK(ABS(obj%GetLeadingCoeff(n=3_I4B) - 2.5_DFP) .LT. tol, &
          "GetLeadingCoeff: k_3 = 5/2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
