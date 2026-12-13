!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing ImportFromToml (toml table) of TimeOpt class
!
! startTime, endTime and dt are given; totalTimeSteps is computed.
! With endTime = 2.1 and dt = 0.7 the quotient is 3.0000000000000004
! in floating point; the expected number of steps is 3.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: exact quotient
BLOCK
  TYPE(toml_table) :: table

  CALL set_value(table, "startTime", 0.0_DFP)
  CALL set_value(table, "endTime", 1.0_DFP)
  CALL set_value(table, "dt", 0.25_DFP)
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%GetTotalTimeSteps() .EQ. 4, &
          "totalTimeSteps for dt = 0.25")
END BLOCK

! Test 2: quotient with round-off
BLOCK
  TYPE(toml_table) :: table

  CALL obj%DEALLOCATE()
  CALL set_value(table, "startTime", 0.0_DFP)
  CALL set_value(table, "endTime", 2.1_DFP)
  CALL set_value(table, "dt", 0.7_DFP)
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%GetTotalTimeSteps() .EQ. 3, &
          "totalTimeSteps for dt = 0.7, endTime = 2.1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
