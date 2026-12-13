!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Reset the exception handler
!
! Reset sets the counters to zero, clears the last message, sets the
! log file unit to 666, makes the log file inactive and sets
! stop-on-error. It also resets the quiet and verbose flags, so set
! the quiet mode again after Reset.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  CALL e%SetStopOnError(math%no)
  CALL e%SetLogFileUnit(77)
  CALL e%RaiseWarning("main::test - a warning")

  CALL e%Reset()
  CALL e%SetQuietMode(math%yes)

  ! Test 1: counters and last message
  BLOCK
    CALL OK(ALL(e%GetCounterAll() == 0), "Reset: counters")
    CALL OK(LEN_TRIM(e%GetLastMessage()) == 0, "Reset: last message")
  END BLOCK

  ! Test 2: log file settings
  BLOCK
    CALL OK(e%GetLogFileUnit() == 666, "Reset: log file unit")
    CALL OK(.NOT. e%IsLogActive(), "Reset: log file inactive")
  END BLOCK

  ! Test 3: stop on error
  BLOCK
    CALL OK(e%IsStopOnError(), "Reset: stop on error")
  END BLOCK

END PROGRAM main
