!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Coefficients of a 1D polynomial
!
! GetCoeff returns the coefficients in the order of GetDegree. An
! empty polynomial returns an array of size zero.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial1D_Class, ONLY: Polynomial1D
USE Polynomial1D_Class, ONLY: Polynomial1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: p = 2x^4 - x gives [-1, 2]
BLOCK
  TYPE(Polynomial1D_) :: p
  REAL(DFP), ALLOCATABLE :: coeff(:)

  p = Polynomial1D(coeff=[2.0_DFP, -1.0_DFP], degree=[4_I4B, 1_I4B], &
                   varname="x")
  coeff = p%GetCoeff()
  CALL OK(SIZE(coeff) .EQ. 2_I4B, "two coefficients")
  CALL OK(ALL(ABS(coeff - [-1.0_DFP, 2.0_DFP]) .LT. tol), &
          "coefficients are [-1, 2]")
END BLOCK

! Test 2: an empty polynomial gives size zero
BLOCK
  TYPE(Polynomial1D_) :: p

  CALL OK(SIZE(p%GetCoeff()) .EQ. 0_I4B, "empty polynomial")
END BLOCK

END PROGRAM main
