!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: ImportFromToml raises an error when the input is too long
!
! The keys vars and expression have the same length limits as the
! arguments of Initiate: TypeUserFunctionOpt%maxVarLen and
! TypeUserFunctionOpt%maxlen. A debug build raises an error for longer
! input. SetStopOnError(.FALSE.) lets the program go on, so the test
! can count the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeUserFunctionOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxLen = TypeUserFunctionOpt%maxlen
INTEGER(I4B), PARAMETER :: maxVarLen = TypeUserFunctionOpt%maxVarLen
TYPE(EquationParser_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a name that is one character too long
! The expression does not use it, so only the length is wrong.
BLOCK
  TYPE(toml_table) :: table
  CALL set_value(table, "expression", "2+1")
  CALL set_value(table, "vars", REPEAT("a", maxVarLen + 1))
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(table=table)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "ImportFromToml: name too long, one error")
END BLOCK

! Test 2: an expression that is too long
! Its first maxLen characters are the valid string x+1.
BLOCK
  TYPE(toml_table) :: table
  CHARACTER(maxLen + 2) :: expr
  expr = "x+1"
  expr(maxLen + 1:maxLen + 2) = "+1"
  CALL set_value(table, "expression", expr)
  CALL set_value(table, "vars", "x")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(table=table)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "ImportFromToml: expression too long, one error")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
