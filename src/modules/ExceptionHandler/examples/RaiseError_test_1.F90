!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Raise an error without stopping the program
!
! RaiseError adds one to the error counter and stores the formatted
! message. It stops the program unless SetStopOnError(.FALSE.) was
! called, as done here.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()
  CALL e%SetStopOnError(math%no)

  CALL e%RaiseError("MyModule.F90::MyMethod() - size mismatch")

  ! Test 1: the program goes on and the counter is one
  BLOCK
    CALL OK(e%GetCounter(EXCEPTION_ERROR) == 1, "RaiseError: counter")
  END BLOCK

  ! Test 2: formatted message
  BLOCK
    CALL OK(INDEX(e%GetLastMessage(), "[ERROR]") > 0, &
            "RaiseError: type tag")
    CALL OK(INDEX(e%GetLastMessage(), "size mismatch") > 0, &
            "RaiseError: text")
  END BLOCK

  CALL e%SetStopOnError(math%yes)
  CALL e%InitCounter()

END PROGRAM main
