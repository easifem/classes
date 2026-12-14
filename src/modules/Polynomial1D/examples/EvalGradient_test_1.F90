!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate the derivative of a 1D polynomial at one point
!
! For p = 1 + 2x + 3x^2 the derivative is p' = 2 + 6x.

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
TYPE(Polynomial1D_) :: p

CALL e%SetQuietMode(math%yes)

p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                 degree=[0_I4B, 1_I4B, 2_I4B], varname="x")

! Test 1: p'(1) = 2 + 6 = 8
BLOCK
  CALL OK(ABS(p%EvalGradient(1.0_DFP) - 8.0_DFP) .LT. tol, "p'(1) is 8")
END BLOCK

! Test 2: p'(0) = 2
BLOCK
  CALL OK(ABS(p%EvalGradient(0.0_DFP) - 2.0_DFP) .LT. tol, "p'(0) is 2")
END BLOCK

! Test 3: the derivative of a constant is zero
BLOCK
  TYPE(Polynomial1D_) :: c

  c = Polynomial1D(coeff=[5.0_DFP], degree=[0_I4B], varname="x")
  CALL OK(ABS(c%EvalGradient(3.0_DFP)) .LT. tol, "constant gives 0")
END BLOCK

CALL p%DEALLOCATE()
END PROGRAM main
