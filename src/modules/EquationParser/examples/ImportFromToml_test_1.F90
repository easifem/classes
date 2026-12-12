!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an EquationParser from a TOML table
!
! ImportFromToml(table) reads two keys of the table: expression, the
! function string, and vars, the variable names. vars may be one
! string or an array of strings. This test builds the table in the
! program, with one variable.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(EquationParser_) :: obj
TYPE(toml_table) :: table

CALL e%SetQuietMode(math%yes)

CALL set_value(table, "expression", "x^2 + 1")
CALL set_value(table, "vars", "x")
CALL obj%ImportFromToml(table=table)

! Test 1: the parser evaluates the expression of the table
BLOCK
  REAL(DFP) :: ans
  ans = obj%Evaluate([3.0_DFP])
  CALL OK(ABS(ans - 10.0_DFP) .LT. tol, "ImportFromToml: x^2+1 at x=3")
END BLOCK

! Test 2: a second evaluation with another value
BLOCK
  REAL(DFP) :: ans
  ans = obj%Evaluate([0.0_DFP])
  CALL OK(ABS(ans - 1.0_DFP) .LT. tol, "ImportFromToml: x^2+1 at x=0")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
