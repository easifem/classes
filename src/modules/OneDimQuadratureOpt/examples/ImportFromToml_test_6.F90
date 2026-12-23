!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Unknown name in the key quadratureType of the toml table
!
! A known name, in any case, gives its integer code and no error.
! An unknown name raises one error in a debug build. A release build does
! not check it, so the test reads it only in a debug build.
! SetStopOnError(.FALSE.) lets the program go on after the error.

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj
INTEGER(I4B) :: aint

CALL e%SetQuietMode(math%yes)

! Test 1: known names
CALL OK(TotalErrors("GaussLegendreLobatto") .EQ. 0_I4B, &
        "known name: no error")
CALL obj%GetParam(quadratureType=aint)
CALL OK(aint .EQ. ipopt%GaussLegendreLobatto, "known name: code")

CALL OK(TotalErrors("gausslegendre") .EQ. 0_I4B, &
        "name in lower case: no error")
CALL obj%GetParam(quadratureType=aint)
CALL OK(aint .EQ. ipopt%GaussLegendre, "name in lower case: code")

#ifdef DEBUG_VER
! Test 2: a typo in the name
CALL OK(TotalErrors("GausLegendre") .EQ. 1_I4B, "unknown name: one error")
#endif

CALL obj%DEALLOCATE()

CONTAINS

! Read a table with the given name, return the number of errors.
FUNCTION TotalErrors(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! value of the key quadratureType
  INTEGER(I4B) :: ans
  !! number of errors
  TYPE(toml_table) :: table

  CALL set_value(table, "quadratureType", name)
  ans = e%GetCounter(EXCEPTION_ERROR)
  CALL e%SetStopOnError(math%no)
  CALL obj%ImportFromToml(table=table)
  CALL e%SetStopOnError(math%yes)
  ans = e%GetCounter(EXCEPTION_ERROR) - ans
END FUNCTION TotalErrors

END PROGRAM main
