!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Raise a warning
!
! RaiseWarning adds one to the warning counter and stores the
! formatted message. A warning never stops the program.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()

  CALL e%RaiseWarning("MyModule.F90::MyMethod() - check input")

  ! Test 1: counters
  BLOCK
    CALL OK(e%GetCounter(EXCEPTION_WARNING) == 1, &
            "RaiseWarning: warning counter")
    CALL OK(e%GetCounter(EXCEPTION_INFORMATION) == 0, &
            "RaiseWarning: information counter unchanged")
  END BLOCK

  ! Test 2: formatted message
  BLOCK
    CALL OK(INDEX(e%GetLastMessage(), "[WARNING]") > 0, &
            "RaiseWarning: type tag")
    CALL OK(INDEX(e%GetLastMessage(), "check input") > 0, &
            "RaiseWarning: text")
  END BLOCK

  CALL e%InitCounter()

END PROGRAM main
