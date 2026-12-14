!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Set and get the unit number of the log file
!
! SetLogFileUnit accepts a unit that is not stdin, stdout, stderr or
! -1. Otherwise it keeps the old unit and raises a warning.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()

  ! Test 1: default unit
  BLOCK
    CALL OK(e%GetLogFileUnit() == 666, "GetLogFileUnit: default")
  END BLOCK

  ! Test 2: valid unit
  BLOCK
    CALL e%SetLogFileUnit(77)
    CALL OK(e%GetLogFileUnit() == 77, "SetLogFileUnit: valid unit")
  END BLOCK

  ! Test 3: invalid unit is refused with a warning
  BLOCK
    CALL e%SetLogFileUnit(-1)
    CALL OK(e%GetLogFileUnit() == 77, &
            "SetLogFileUnit: unit -1 refused")
    CALL OK(e%GetCounter(EXCEPTION_WARNING) == 1, &
            "SetLogFileUnit: warning raised")
  END BLOCK

  CALL e%InitCounter()

END PROGRAM main
