!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Set and query the stop-on-error flag
!
! By default RaiseError stops the program. SetStopOnError(.FALSE.)
! lets the program go on after an error. IsStopOnError returns the
! flag.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  ! Test 1: default value
  BLOCK
    CALL OK(e%IsStopOnError(), "IsStopOnError: default")
  END BLOCK

  ! Test 2: switch off and on
  BLOCK
    CALL e%SetStopOnError(math%no)
    CALL OK(.NOT. e%IsStopOnError(), "SetStopOnError: false")
    CALL e%SetStopOnError(math%yes)
    CALL OK(e%IsStopOnError(), "SetStopOnError: true")
  END BLOCK

END PROGRAM main
