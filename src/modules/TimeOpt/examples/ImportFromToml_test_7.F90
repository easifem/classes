!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Testing the current time after ImportFromToml of TimeOpt class
!
! The import sets the current time to startTime and the current time step
! to 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: toml table with a non-zero startTime
BLOCK
  TYPE(toml_table) :: table

  CALL set_value(table, "startTime", 2.0_DFP)
  CALL set_value(table, "totalTimeSteps", 4)
  CALL set_value(table, "dt", 0.5_DFP)
  CALL obj%ImportFromToml(table=table)
  CALL OK(ABS(obj%GetCurrentTime() - 2.0_DFP) .LT. tol, &
          "table: currentTime is startTime")
  CALL OK(obj%GetCurrentTimeStep() .EQ. 1, "table: currentTimeStep is 1")
  CALL obj%UpdateCurrentTime()
  CALL OK(ABS(obj%GetCurrentTime() - 2.5_DFP) .LT. tol, &
          "table: UpdateCurrentTime adds dt to startTime")
END BLOCK

! Test 2: toml table without startTime
BLOCK
  TYPE(toml_table) :: table

  CALL obj%DEALLOCATE()
  CALL set_value(table, "totalTimeSteps", 4)
  CALL obj%ImportFromToml(table=table)
  CALL OK(ABS(obj%GetCurrentTime()) .LT. tol, &
          "no startTime: currentTime is 0")
END BLOCK

! Test 3: toml file with startTime = 0.5
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%ImportFromToml(tomlName="timeOpt", &
                          filename="./ImportFromToml_test_2.toml")
  CALL OK(ABS(obj%GetCurrentTime() - 0.5_DFP) .LT. tol, &
          "file: currentTime is startTime")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
