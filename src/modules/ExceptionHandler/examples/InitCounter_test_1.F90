!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Reset the exception counters and the last message
!
! InitCounter sets all counters to zero and clears the last message.
! The quiet, verbose, log and stop settings are kept.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  CALL e%RaiseWarning("main::test - a warning")
  CALL OK(e%GetCounter(EXCEPTION_WARNING) == 1, &
          "RaiseWarning: counter before InitCounter")

  CALL e%InitCounter()

  ! Test 1: counters are zero
  BLOCK
    CALL OK(ALL(e%GetCounterAll() == 0), "InitCounter: counters")
  END BLOCK

  ! Test 2: last message is empty
  BLOCK
    CALL OK(LEN_TRIM(e%GetLastMessage()) == 0, &
            "InitCounter: last message")
  END BLOCK

  ! Test 3: settings are kept
  BLOCK
    CALL OK(e%IsQuietMode(), "InitCounter: quiet mode kept")
  END BLOCK

END PROGRAM main
