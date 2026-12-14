!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetRecurrenceCoeff method of Jacobi1D class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Jacobi1D_Class, ONLY: Jacobi1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(Jacobi1D_), POINTER :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Legendre polynomials: alpha = beta = 0
obj => Jacobi1D_Pointer(varname="x", n=2_I4B, alpha=0.0_DFP, &
                        beta=0.0_DFP)

! Test 1: monic Legendre coefficients for n = 3
! alpha_j = 0, beta_0 = 2, beta_1 = 1/3, beta_2 = 4/15
BLOCK
  REAL(DFP) :: ans(0:2, 2), expect(0:2)
  ans = obj%GetRecurrenceCoeff(n=3_I4B)
  expect = [2.0_DFP, 1.0_DFP / 3.0_DFP, 4.0_DFP / 15.0_DFP]
  CALL OK(ALL(ABS(ans(:, 1)) .LT. tol), &
          "GetRecurrenceCoeff: alpha_j = 0")
  CALL OK(ALL(ABS(ans(:, 2) - expect) .LT. tol), &
          "GetRecurrenceCoeff: beta_j of Legendre")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
