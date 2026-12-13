!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Write exception messages to a log file
!
! Open a formatted, sequential file for writing on a positive unit.
! Pass the unit to SetLogFileUnit, then call SetLogActive(.TRUE.).
! Messages whose type is verbose are then written to the log file.
! IsLogActive checks the file again each time it is called.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  INTEGER(I4B), PARAMETER :: logUnit = 91
  CHARACTER(*), PARAMETER :: logFile = "SetLogActive_test_1.log"

  CALL e%SetQuietMode(math%yes)
  CALL e%SetVerboseMode(math%yes)

  OPEN (UNIT=logUnit, FILE=logFile, STATUS="REPLACE", &
        ACTION="WRITE", FORM="FORMATTED", ACCESS="SEQUENTIAL")
  CALL e%SetLogFileUnit(logUnit)

  ! Test 1: log file is active
  BLOCK
    CALL e%SetLogActive(math%yes)
    CALL OK(e%IsLogActive(), "SetLogActive: active")
  END BLOCK

  ! Test 2: a warning is written to the log file
  BLOCK
    CHARACTER(512) :: aline
    CHARACTER(256) :: iomsg
    INTEGER(I4B) :: ios, unitno
    LOGICAL :: found

    CALL e%RaiseWarning("MyModule.F90::MyMethod() - logged warning")
    CALL e%SetLogActive(math%no)
    CLOSE (logUnit)

    found = .FALSE.
    OPEN (NEWUNIT=unitno, FILE=logFile, STATUS="OLD", ACTION="READ")
    readLoop: DO
      READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) aline
      IF (ios .NE. 0) EXIT readLoop
      IF (INDEX(aline, "logged warning") .GT. 0) found = .TRUE.
    END DO readLoop
    CLOSE (unitno, STATUS="DELETE")
    CALL OK(found, "SetLogActive: warning in log file")
  END BLOCK

  ! Test 3: log file is inactive
  BLOCK
    CALL OK(.NOT. e%IsLogActive(), "SetLogActive: inactive")
  END BLOCK

  CALL e%InitCounter()

END PROGRAM main
