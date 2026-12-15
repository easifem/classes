!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing ImportFromToml of TimeOpt class with all time values
!
! startTime, endTime, totalTimeSteps and dt are all given and agree.
! The values are kept as given.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: all four values from a toml file
BLOCK
  CALL obj%ImportFromToml(tomlName="timeOpt", &
                          filename="./ImportFromToml_test_5.toml")
  CALL OK(obj%GetTotalTimeSteps() .EQ. 10, "file: totalTimeSteps")
  CALL OK(ABS(obj%GetTimeStepSize() - 0.1_DFP) .LT. tol, "file: dt")
  CALL OK(ABS(obj%GetStartTime()) .LT. tol, "file: startTime")
  CALL OK(ABS(obj%GetEndTime() - 1.0_DFP) .LT. tol, "file: endTime")
END BLOCK

! Test 2: all four values from a toml table, dt is a rounded value
BLOCK
  TYPE(toml_table) :: table

  CALL obj%DEALLOCATE()
  CALL set_value(table, "startTime", 1.0_DFP)
  CALL set_value(table, "endTime", 2.0_DFP)
  CALL set_value(table, "totalTimeSteps", 3_I4B)
  CALL set_value(table, "dt", 0.3333333_DFP)
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%GetTotalTimeSteps() .EQ. 3, "table: totalTimeSteps")
  CALL OK(ABS(obj%GetTimeStepSize() - 0.3333333_DFP) .LT. tol, &
          "table: dt is kept")
  CALL OK(ABS(obj%GetStartTime() - 1.0_DFP) .LT. tol, "table: startTime")
  CALL OK(ABS(obj%GetEndTime() - 2.0_DFP) .LT. tol, &
          "table: endTime is kept")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
