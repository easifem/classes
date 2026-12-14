!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetRecurrenceCoeff2 method of JacobiSpace1D class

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

! Test 1: P_{j+1} = (A_j x + B_j) P_j - C_j P_{j-1}
! Legendre: A_j = (2j+1)/(j+1), B_j = 0, C_j = j/(j+1)
BLOCK
  REAL(DFP) :: ans(0:2, 3)
  ans = obj%GetRecurrenceCoeff2(n=3_I4B)
  CALL OK(ALL(ABS(ans(:, 1) - [1.0_DFP, 1.5_DFP, 5.0_DFP / 3.0_DFP]) &
              .LT. tol), "GetRecurrenceCoeff2: A_j")
  CALL OK(ALL(ABS(ans(:, 2)) .LT. tol), "GetRecurrenceCoeff2: B_j = 0")
  CALL OK(ALL(ABS(ans(1:2, 3) - [0.5_DFP, 2.0_DFP / 3.0_DFP]) .LT. tol), &
          "GetRecurrenceCoeff2: C_1 and C_2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
