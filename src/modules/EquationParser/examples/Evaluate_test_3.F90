!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Numbers in an EquationParser expression
!
! A number may have a decimal point and an exponent with e, E, d or
! D, such as 1.5e2, 1e-3, .5 or 2.5D0. A sign in the exponent is
! not read as an operator. All checks use t = 2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: numbers with an exponent
BLOCK
  CALL OK(ABS(EvalT("1.5e2*t") - 300.0_DFP) .LT. tol, &
          "Evaluate: 1.5e2*t")
  CALL OK(ABS(EvalT("t*1e-3") - 0.002_DFP) .LT. tol, "Evaluate: t*1e-3")
  CALL OK(ABS(EvalT("t*1E+1") - 20.0_DFP) .LT. tol, "Evaluate: t*1E+1")
  CALL OK(ABS(EvalT("2.5D0+t") - 4.5_DFP) .LT. tol, "Evaluate: 2.5D0+t")
END BLOCK

! Test 2: a number that starts with a decimal point
BLOCK
  CALL OK(ABS(EvalT(".5*t") - 1.0_DFP) .LT. tol, "Evaluate: .5*t")
END BLOCK

! Test 3: a subtraction right after a number with an exponent
BLOCK
  CALL OK(ABS(EvalT("1e1-t") - 8.0_DFP) .LT. tol, "Evaluate: 1e1-t")
END BLOCK

! Test 4: a variable alone, and with a sign
BLOCK
  CALL OK(ABS(EvalT("t") - 2.0_DFP) .LT. tol, "Evaluate: t")
  CALL OK(ABS(EvalT("-t") + 2.0_DFP) .LT. tol, "Evaluate: -t")
END BLOCK

CONTAINS

! Initiate a parser with the variable t, and evaluate expr at t = 2.
FUNCTION EvalT(expr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: expr
  !! expression
  REAL(DFP) :: ans
  !! value of the expression
  TYPE(EquationParser_) :: parser

  CALL parser%Initiate(funcStr=expr, var=["t"])
  ans = parser%Evaluate([2.0_DFP])
  CALL parser%DEALLOCATE()
END FUNCTION EvalT

END PROGRAM main
