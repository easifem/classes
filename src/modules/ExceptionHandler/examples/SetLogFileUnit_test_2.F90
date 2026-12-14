!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: SetLogFileUnit accepts a unit from OPEN(NEWUNIT=...)
!
! OPEN(NEWUNIT=...) returns a negative unit. SetLogFileUnit accepts it
! without a warning, and SetLogActive turns the log file on.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  INTEGER(I4B) :: logUnit, oldUnit

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()
  oldUnit = e%GetLogFileUnit()

  OPEN (NEWUNIT=logUnit, FILE="SetLogFileUnit_test_2.log", &
        ACTION="WRITE", STATUS="REPLACE")

  CALL e%SetLogFileUnit(logUnit)

  ! Test 1: the unit is accepted
  BLOCK
    CALL OK(e%GetLogFileUnit() == logUnit, &
            "SetLogFileUnit: NEWUNIT unit accepted")
  END BLOCK

  ! Test 2: no warning is raised
  BLOCK
    CALL OK(e%GetCounter(EXCEPTION_WARNING) == 0, &
            "SetLogFileUnit: no warning")
  END BLOCK

  ! Test 3: the log file can be turned on
  BLOCK
    CALL e%SetLogActive(math%yes)
    CALL OK(e%IsLogActive(), "SetLogActive: NEWUNIT log file active")
  END BLOCK

  CALL e%SetLogActive(math%no)
  CLOSE (logUnit, STATUS="DELETE")
  CALL e%SetLogFileUnit(oldUnit)
  CALL e%InitCounter()

END PROGRAM main
