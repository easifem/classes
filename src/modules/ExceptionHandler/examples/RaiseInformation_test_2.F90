!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: A logged information message keeps the quiet flag
!
! When the log file is active, RaiseInformation writes the message to
! the log file and not to standard error. It does not change the quiet
! flag for information. After SetLogActive(.FALSE.), information goes
! to standard error again.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  INTEGER(I4B), PARAMETER :: logUnit = 91
  CHARACTER(*), PARAMETER :: logFile = "RaiseInformation_test_2.log"

  CALL e%SetQuietMode(math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%no)
  CALL e%SetVerboseMode(EXCEPTION_INFORMATION, math%yes)

  OPEN (UNIT=logUnit, FILE=logFile, STATUS="REPLACE", &
        ACTION="WRITE", FORM="FORMATTED", ACCESS="SEQUENTIAL")
  CALL e%SetLogFileUnit(logUnit)
  CALL e%SetLogActive(math%yes)

  CALL e%RaiseInformation("MyModule.F90::MyMethod() - hello")

  CALL e%SetLogActive(math%no)
  CLOSE (logUnit, STATUS="DELETE")

  ! Test 1: quiet flag for information is unchanged
  BLOCK
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_INFORMATION), &
            "RaiseInformation: quiet flag unchanged")
  END BLOCK

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()

END PROGRAM main
