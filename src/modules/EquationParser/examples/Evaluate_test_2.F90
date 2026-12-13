!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate the math functions with EquationParser
!
! The parser knows abs, exp, log10, log, sqrt, sinh, cosh, tanh, sin,
! cos, tan, asin, acos and atan. Function names are not case
! sensitive. All checks use x = 0.5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x = 0.5_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: abs, exp, log, log10 and sqrt
BLOCK
  CALL OK(ABS(EvalX("abs(-x)") - x) .LT. tol, "Evaluate: abs")
  CALL OK(ABS(EvalX("exp(x)") - EXP(x)) .LT. tol, "Evaluate: exp")
  CALL OK(ABS(EvalX("log(x)") - LOG(x)) .LT. tol, "Evaluate: log")
  CALL OK(ABS(EvalX("log10(x)") - LOG10(x)) .LT. tol, "Evaluate: log10")
  CALL OK(ABS(EvalX("sqrt(x)") - SQRT(x)) .LT. tol, "Evaluate: sqrt")
END BLOCK

! Test 2: hyperbolic functions
BLOCK
  CALL OK(ABS(EvalX("sinh(x)") - SINH(x)) .LT. tol, "Evaluate: sinh")
  CALL OK(ABS(EvalX("cosh(x)") - COSH(x)) .LT. tol, "Evaluate: cosh")
  CALL OK(ABS(EvalX("tanh(x)") - TANH(x)) .LT. tol, "Evaluate: tanh")
END BLOCK

! Test 3: trigonometric functions and their inverses
BLOCK
  CALL OK(ABS(EvalX("sin(x)") - SIN(x)) .LT. tol, "Evaluate: sin")
  CALL OK(ABS(EvalX("cos(x)") - COS(x)) .LT. tol, "Evaluate: cos")
  CALL OK(ABS(EvalX("tan(x)") - TAN(x)) .LT. tol, "Evaluate: tan")
  CALL OK(ABS(EvalX("asin(x)") - ASIN(x)) .LT. tol, "Evaluate: asin")
  CALL OK(ABS(EvalX("acos(x)") - ACOS(x)) .LT. tol, "Evaluate: acos")
  CALL OK(ABS(EvalX("atan(x)") - ATAN(x)) .LT. tol, "Evaluate: atan")
END BLOCK

! Test 4: function names are not case sensitive
BLOCK
  CALL OK(ABS(EvalX("SIN(x)") - SIN(x)) .LT. tol, "Evaluate: SIN")
  CALL OK(ABS(EvalX("Exp(x)") - EXP(x)) .LT. tol, "Evaluate: Exp")
END BLOCK

! Test 5: functions in larger expressions
BLOCK
  CALL OK(ABS(EvalX("sin(x)^2+cos(x)^2") - 1.0_DFP) .LT. tol, &
          "Evaluate: sin^2+cos^2")
  CALL OK(ABS(EvalX("-sin(x)") + SIN(x)) .LT. tol, "Evaluate: -sin(x)")
  CALL OK(ABS(EvalX("sqrt(abs(x-4))") - SQRT(3.5_DFP)) .LT. tol, &
          "Evaluate: nested functions")
  CALL OK(ABS(EvalX("2*exp(-x)") - 2.0_DFP * EXP(-x)) .LT. tol, &
          "Evaluate: 2*exp(-x)")
END BLOCK

CONTAINS

! Initiate a parser with the variable x, and evaluate expr at x.
FUNCTION EvalX(expr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: expr
  !! expression
  REAL(DFP) :: ans
  !! value of the expression
  TYPE(EquationParser_) :: parser

  CALL parser%Initiate(funcStr=expr, var=["x"])
  ans = parser%Evaluate([x])
  CALL parser%DEALLOCATE()
END FUNCTION EvalX

END PROGRAM main
