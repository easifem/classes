!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Math errors in an EquationParser expression give IEEE values
!
! Division by zero gives infinity. The square root of a negative number
! is not a number (NaN). A debug build also raises an error and stops.
! Here SetStopOnError(.FALSE.) lets the program go on, so the checks
! hold in debug and release builds.

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_NAN
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: maxReal = HUGE(1.0_DFP)

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: division by zero
BLOCK
  CALL OK(EvalX("1/x", 0.0_DFP) .GT. maxReal, "Evaluate: 1/0")
  CALL OK(EvalX("-1/x", 0.0_DFP) .LT. -maxReal, "Evaluate: -1/0")
END BLOCK

! Test 2: logarithm of zero and of a negative number
BLOCK
  CALL OK(EvalX("log(x)", 0.0_DFP) .LT. -maxReal, "Evaluate: log(0)")
  CALL OK(IEEE_IS_NAN(EvalX("log(x)", -4.0_DFP)), "Evaluate: log(-4)")
  CALL OK(IEEE_IS_NAN(EvalX("log10(x)", -4.0_DFP)), &
          "Evaluate: log10(-4)")
END BLOCK

! Test 3: square root of a negative number
BLOCK
  CALL OK(IEEE_IS_NAN(EvalX("sqrt(x)", -4.0_DFP)), "Evaluate: sqrt(-4)")
END BLOCK

! Test 4: asin and acos outside [-1, 1]
BLOCK
  CALL OK(IEEE_IS_NAN(EvalX("asin(x)", 2.0_DFP)), "Evaluate: asin(2)")
  CALL OK(IEEE_IS_NAN(EvalX("acos(x)", -2.0_DFP)), "Evaluate: acos(-2)")
END BLOCK

CALL e%SetStopOnError(math%yes)

! Test 5: the limits of the valid range raise no error
BLOCK
  REAL(DFP) :: ans
  ans = EvalX("sqrt(x)", 0.0_DFP)
  CALL OK(ABS(ans) .LT. tol, "Evaluate: sqrt(0)")
  ans = EvalX("asin(x)", 1.0_DFP)
  CALL OK(ABS(ans - ASIN(1.0_DFP)) .LT. tol, "Evaluate: asin(1)")
  ans = EvalX("acos(x)", -1.0_DFP)
  CALL OK(ABS(ans - ACOS(-1.0_DFP)) .LT. tol, "Evaluate: acos(-1)")
END BLOCK

CONTAINS

! Initiate a parser with the variable x, and evaluate expr at x = val.
FUNCTION EvalX(expr, val) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: expr
  !! expression
  REAL(DFP), INTENT(IN) :: val
  !! value of x
  REAL(DFP) :: ans
  !! value of the expression
  TYPE(EquationParser_) :: parser

  CALL parser%Initiate(funcStr=expr, var=["x"])
  ans = parser%Evaluate([val])
  CALL parser%DEALLOCATE()
END FUNCTION EvalX

END PROGRAM main
