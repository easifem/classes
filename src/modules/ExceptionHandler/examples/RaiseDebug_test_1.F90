!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Raise a debug message
!
! RaiseDebug adds one to the debug counter and stores the formatted
! message. A debug message never stops the program.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()

  CALL e%RaiseDebug("MyModule.F90::MyMethod() - value is 3")

  ! Test 1: counter
  BLOCK
    CALL OK(e%GetCounter(EXCEPTION_DEBUG) == 1, "RaiseDebug: counter")
  END BLOCK

  ! Test 2: formatted message
  BLOCK
    CALL OK(INDEX(e%GetLastMessage(), "[DEBUG]") > 0, &
            "RaiseDebug: type tag")
    CALL OK(INDEX(e%GetLastMessage(), "value is 3") > 0, &
            "RaiseDebug: text")
  END BLOCK

  CALL e%InitCounter()

END PROGRAM main
