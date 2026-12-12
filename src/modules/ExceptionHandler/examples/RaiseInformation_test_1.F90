!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Raise an information message
!
! Write the message as "module::method - text". RaiseInformation adds
! one to the information counter and stores the formatted message,
! which GetLastMessage returns. In quiet mode nothing is printed.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE ExceptionHandler_Class, ONLY: EXCEPTION_MAX_MESG_LENGTH
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(EXCEPTION_MAX_MESG_LENGTH) :: lastMesg

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()

  CALL e%RaiseInformation("MyModule.F90::MyMethod() - hello")
  lastMesg = e%GetLastMessage()

  ! Test 1: counter
  BLOCK
    CALL OK(e%GetCounter(EXCEPTION_INFORMATION) == 1, &
            "RaiseInformation: counter")
  END BLOCK

  ! Test 2: formatted message
  BLOCK
    CALL OK(INDEX(lastMesg, "[INFORMATION]") > 0, &
            "RaiseInformation: type tag")
    CALL OK(INDEX(lastMesg, "[Module] MyModule.F90") > 0, &
            "RaiseInformation: module name")
    CALL OK(INDEX(lastMesg, "[Method] MyMethod()") > 0, &
            "RaiseInformation: method name")
    CALL OK(INDEX(lastMesg, "hello") > 0, "RaiseInformation: text")
  END BLOCK

  ! Test 3: a second message
  BLOCK
    CALL e%RaiseInformation("MyModule.F90::MyMethod() - again")
    CALL OK(e%GetCounter(EXCEPTION_INFORMATION) == 2, &
            "RaiseInformation: counter after two calls")
  END BLOCK

  CALL e%InitCounter()

END PROGRAM main
