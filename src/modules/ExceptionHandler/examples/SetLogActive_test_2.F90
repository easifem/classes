!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: The log file stays off when its unit is not open
!
! SetLogActive(.TRUE.) checks the log file with CheckLogFileOK. If the
! unit is not open, the log file stays off. A warning raised afterwards
! does not write to the unit, so the unit stays closed.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  INTEGER(I4B), PARAMETER :: logUnit = 93
  LOGICAL :: isOpen

  CALL e%SetQuietMode(math%yes)
  CALL e%SetVerboseMode(math%yes)

  CALL e%SetLogFileUnit(logUnit)
  CALL e%SetLogActive(math%yes)
  CALL e%RaiseWarning("MyModule.F90::MyMethod() - not logged")

  ! Test 1: nothing was written to the unopened unit
  BLOCK
    INQUIRE (UNIT=logUnit, OPENED=isOpen)
    CALL OK(.NOT. isOpen, "SetLogActive: unopened unit not used")
  END BLOCK

  IF (isOpen) CLOSE (logUnit, STATUS="DELETE")

  ! Test 2: log file is inactive
  BLOCK
    CALL OK(.NOT. e%IsLogActive(), "SetLogActive: inactive")
  END BLOCK

  CALL e%SetLogActive(math%no)
  CALL e%InitCounter()

END PROGRAM main
