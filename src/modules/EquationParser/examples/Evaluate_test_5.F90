!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: A sign after an operator in an EquationParser expression
!
! One sign may follow an operator, as in x^-1, 2*-y or x--y. The sign
! needs no brackets. It applies to the operand on its right. All checks
! use x = 2 and y = 3.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a minus sign after ^, * and /
BLOCK
  CALL OK(ABS(EvalXY("x^-1") - 0.5_DFP) .LT. tol, "Evaluate: x^-1")
  CALL OK(ABS(EvalXY("x**-y") - 0.125_DFP) .LT. tol, "Evaluate: x**-y")
  CALL OK(ABS(EvalXY("2*-y") + 6.0_DFP) .LT. tol, "Evaluate: 2*-y")
  CALL OK(ABS(EvalXY("x/-2") + 1.0_DFP) .LT. tol, "Evaluate: x/-2")
END BLOCK

! Test 2: a sign after + and -
BLOCK
  CALL OK(ABS(EvalXY("x+-y") + 1.0_DFP) .LT. tol, "Evaluate: x+-y")
  CALL OK(ABS(EvalXY("x--y") - 5.0_DFP) .LT. tol, "Evaluate: x--y")
  CALL OK(ABS(EvalXY("x-+y") + 1.0_DFP) .LT. tol, "Evaluate: x-+y")
END BLOCK

! Test 3: a plus sign after *
BLOCK
  CALL OK(ABS(EvalXY("x*+y") - 6.0_DFP) .LT. tol, "Evaluate: x*+y")
END BLOCK

! Test 4: a sign before a bracket, a function and a number
BLOCK
  CALL OK(ABS(EvalXY("x*-(y+1)") + 8.0_DFP) .LT. tol, &
          "Evaluate: x*-(y+1)")
  CALL OK(ABS(EvalXY("x*-abs(y)") + 6.0_DFP) .LT. tol, &
          "Evaluate: x*-abs(y)")
  CALL OK(ABS(EvalXY("x*-1.5e-1") + 0.3_DFP) .LT. tol, &
          "Evaluate: x*-1.5e-1")
END BLOCK

! Test 5: signs inside a longer expression
BLOCK
  CALL OK(ABS(EvalXY("-x*-y+1") - 7.0_DFP) .LT. tol, &
          "Evaluate: -x*-y+1")
  CALL OK(ABS(EvalXY("y*x^-1-1") - 0.5_DFP) .LT. tol, &
          "Evaluate: y*x^-1-1")
END BLOCK

CONTAINS

! Initiate a parser with x and y, and evaluate expr at (2, 3).
FUNCTION EvalXY(expr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: expr
  !! expression
  REAL(DFP) :: ans
  !! value of the expression
  TYPE(EquationParser_) :: parser

  CALL parser%Initiate(funcStr=expr, var=["x", "y"])
  ans = parser%Evaluate([2.0_DFP, 3.0_DFP])
  CALL parser%DEALLOCATE()
END FUNCTION EvalXY

END PROGRAM main
