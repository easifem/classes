!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate a 1D polynomial at one point
!
! EvalScalar, also called through the generic Eval, returns
! sum(coeff * x**degree).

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

! p = 1 + 2x + 3x^2
p = Polynomial1D(coeff=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                 degree=[0_I4B, 1_I4B, 2_I4B], varname="x")

! Test 1: value at x = 2 is 1 + 4 + 12 = 17
BLOCK
  CALL OK(ABS(p%EvalScalar(2.0_DFP) - 17.0_DFP) .LT. tol, "p(2) is 17")
END BLOCK

! Test 2: value at x = 0 is the constant term
BLOCK
  CALL OK(ABS(p%Eval(0.0_DFP) - 1.0_DFP) .LT. tol, "p(0) is 1")
END BLOCK

! Test 3: value at x = -1 is 1 - 2 + 3 = 2
BLOCK
  CALL OK(ABS(p%Eval(-1.0_DFP) - 2.0_DFP) .LT. tol, "p(-1) is 2")
END BLOCK

CALL p%DEALLOCATE()
END PROGRAM main
