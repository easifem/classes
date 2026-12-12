!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate the operators + - * / ^ and ** with EquationParser
!
! The parser knows the operators +, -, *, / and ^. It reads ** as ^.
! The priority is the usual one: ^ first, then * and /, then + and -.
! A chain of - or / is evaluated from left to right. A sign after an
! operator needs parentheses, as in x^(-1) or 2*(-y). All checks use
! x = 2 and y = 3.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the five operators
BLOCK
  CALL OK(ABS(EvalXY("x+y") - 5.0_DFP) .LT. tol, "Evaluate: x+y")
  CALL OK(ABS(EvalXY("x-y") + 1.0_DFP) .LT. tol, "Evaluate: x-y")
  CALL OK(ABS(EvalXY("x*y") - 6.0_DFP) .LT. tol, "Evaluate: x*y")
  CALL OK(ABS(EvalXY("x/y") - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "Evaluate: x/y")
  CALL OK(ABS(EvalXY("x^y") - 8.0_DFP) .LT. tol, "Evaluate: x^y")
END BLOCK

! Test 2: ** is the same as ^
BLOCK
  CALL OK(ABS(EvalXY("x**y") - 8.0_DFP) .LT. tol, "Evaluate: x**y")
END BLOCK

! Test 3: priority of the operators and parentheses
BLOCK
  CALL OK(ABS(EvalXY("x+y*2") - 8.0_DFP) .LT. tol, "Evaluate: x+y*2")
  CALL OK(ABS(EvalXY("(x+y)*2") - 10.0_DFP) .LT. tol, &
          "Evaluate: (x+y)*2")
  CALL OK(ABS(EvalXY("x*y^2") - 18.0_DFP) .LT. tol, "Evaluate: x*y^2")
  CALL OK(ABS(EvalXY("((x))") - 2.0_DFP) .LT. tol, "Evaluate: ((x))")
END BLOCK

! Test 4: chains of - and / go from left to right
BLOCK
  CALL OK(ABS(EvalXY("x-y-1") + 2.0_DFP) .LT. tol, "Evaluate: x-y-1")
  CALL OK(ABS(EvalXY("x-y+1") - 0.0_DFP) .LT. tol, "Evaluate: x-y+1")
  CALL OK(ABS(EvalXY("x/y/2") - 1.0_DFP / 3.0_DFP) .LT. tol, &
          "Evaluate: x/y/2")
END BLOCK

! Test 5: signs
BLOCK
  CALL OK(ABS(EvalXY("-x^2") + 4.0_DFP) .LT. tol, "Evaluate: -x^2")
  CALL OK(ABS(EvalXY("-(x+y)") + 5.0_DFP) .LT. tol, "Evaluate: -(x+y)")
  CALL OK(ABS(EvalXY("x^(-1)") - 0.5_DFP) .LT. tol, "Evaluate: x^(-1)")
  CALL OK(ABS(EvalXY("2*(-y)") + 6.0_DFP) .LT. tol, "Evaluate: 2*(-y)")
  CALL OK(ABS(EvalXY("+x") - 2.0_DFP) .LT. tol, "Evaluate: +x")
END BLOCK

CONTAINS

! Initiate a parser with the variables x and y, and evaluate expr
! at x = 2 and y = 3.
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
