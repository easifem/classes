!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build an EquationParser with the EquationParser function
!
! EquationParser(funcStr, var) returns a new parser. It is the same
! as declaring a parser and calling Initiate.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(EquationParser_) :: obj

CALL e%SetQuietMode(math%yes)

obj = EquationParser(funcStr="x^2+y", var=["x", "y"])

! Test 1: the new parser evaluates the expression
BLOCK
  REAL(DFP) :: ans
  ans = obj%Evaluate([3.0_DFP, 1.0_DFP])
  CALL OK(ABS(ans - 10.0_DFP) .LT. tol, "EquationParser: x^2+y")
END BLOCK

! Test 2: it gives the same value as Initiate
BLOCK
  TYPE(EquationParser_) :: obj2
  REAL(DFP) :: ans, ans2
  CALL obj2%Initiate(funcStr="x^2+y", var=["x", "y"])
  ans = obj%Evaluate([-2.0_DFP, 0.5_DFP])
  ans2 = obj2%Evaluate([-2.0_DFP, 0.5_DFP])
  CALL OK(ABS(ans - ans2) .LT. tol, "EquationParser: same as Initiate")
  CALL obj2%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
