!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Check that the log file unit can be written
!
! CheckLogFileOK checks that the log file unit is open, formatted,
! sequential and writable. If all checks pass, the log file becomes
! active. Each failed check raises a debug message and leaves the log
! file inactive.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  INTEGER(I4B), PARAMETER :: logUnit = 92

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()
  CALL e%SetLogFileUnit(logUnit)

  ! Test 1: unit is not open
  BLOCK
    CALL e%CheckLogFileOK()
    CALL OK(e%GetCounter(EXCEPTION_DEBUG) .GT. 0, &
            "CheckLogFileOK: closed unit raises debug")
    CALL OK(.NOT. e%IsLogActive(), &
            "CheckLogFileOK: closed unit, log inactive")
  END BLOCK

  ! Test 2: unit is open for writing
  BLOCK
    CALL e%InitCounter()
    OPEN (UNIT=logUnit, STATUS="SCRATCH", ACTION="READWRITE", &
          FORM="FORMATTED", ACCESS="SEQUENTIAL")
    CALL e%CheckLogFileOK()
    CALL OK(e%GetCounter(EXCEPTION_DEBUG) == 0, &
            "CheckLogFileOK: open unit, no debug message")
    CALL OK(e%IsLogActive(), "CheckLogFileOK: open unit, log active")
    CALL e%SetLogActive(math%no)
    CLOSE (logUnit)
  END BLOCK

  CALL e%InitCounter()

END PROGRAM main
