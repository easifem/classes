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
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: add_array
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_array
USE tomlf, ONLY: toml_table
IMPLICIT NONE

CHARACTER(*), PARAMETER :: gl = "GaussLegendre"
CHARACTER(*), PARAMETER :: gll = "GaussLegendreLobatto"
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: known names, one for all directions or one per direction
CALL OK(TotalErrors([CHARACTER(20) :: gll]) .EQ. 0_I4B, &
        "one known name: no error")
CALL OK(TotalErrors([CHARACTER(20) :: gl, gll, "gausslegendre"]) &
        .EQ. 0_I4B, "three known names: no error")
CALL OK(ALL(GetTypes() .EQ. [ipopt%GaussLegendre, &
                             ipopt%GaussLegendreLobatto, &
                             ipopt%GaussLegendre]), &
        "three known names: codes")

#ifdef DEBUG_VER
! Test 2: a typo in one name, one error for each unknown name
CALL OK(TotalErrors([CHARACTER(20) :: "GausLegendre"]) .EQ. 1_I4B, &
        "one unknown name: one error")
CALL OK(TotalErrors([CHARACTER(20) :: gl, "GausLegendre", gl]) &
        .EQ. 1_I4B, "unknown name in direction 2: one error")
CALL OK(TotalErrors([CHARACTER(20) :: "abc", gl, "GausLegendre"]) &
        .EQ. 2_I4B, "two unknown names: two errors")
#endif

CALL obj%DEALLOCATE()

CONTAINS

! Quadrature types of the three directions
FUNCTION GetTypes() RESULT(ans)
  INTEGER(I4B) :: ans(3)
  !! integer codes
  CALL obj%GetParam(quadratureType1=ans(1), quadratureType2=ans(2), &
                    quadratureType3=ans(3))
END FUNCTION GetTypes

! Read a table with the given names, return the number of errors.
FUNCTION TotalErrors(names) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: names(:)
  !! values of the key quadratureType; one name is written as a string
  INTEGER(I4B) :: ans
  !! number of errors
  TYPE(toml_table) :: table
  TYPE(toml_array), POINTER :: array
  INTEGER(I4B) :: ii

  table = toml_table()
  IF (SIZE(names) .EQ. 1) THEN
    CALL set_value(table, "quadratureType", TRIM(names(1)))
  ELSE
    CALL add_array(table, "quadratureType", array)
    DO ii = 1, SIZE(names)
      CALL set_value(array, ii, TRIM(names(ii)))
    END DO
  END IF

  ans = e%GetCounter(EXCEPTION_ERROR)
  CALL e%SetStopOnError(math%no)
  CALL obj%ImportFromToml(table=table)
  CALL e%SetStopOnError(math%yes)
  ans = e%GetCounter(EXCEPTION_ERROR) - ans
END FUNCTION TotalErrors

END PROGRAM main
