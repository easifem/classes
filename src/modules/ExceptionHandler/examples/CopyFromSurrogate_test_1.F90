!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: CopyFromSurrogate on a handler without a surrogate
!
! CopyFromSurrogate copies the state of the surrogate into the handler.
! If the handler has no surrogate, it does nothing.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: CopyFromSurrogate
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)
  CALL e%InitCounter()
  CALL e%SetCounter(EXCEPTION_WARNING, 3)
  CALL e%SetStopOnError(math%no)

  CALL CopyFromSurrogate(e)

  ! Test 1: counter is unchanged
  BLOCK
    CALL OK(e%GetCounter(EXCEPTION_WARNING) == 3, &
            "CopyFromSurrogate: counter unchanged")
  END BLOCK

  ! Test 2: stop-on-error flag is unchanged
  BLOCK
    CALL OK(.NOT. e%IsStopOnError(), &
            "CopyFromSurrogate: stop-on-error unchanged")
  END BLOCK

  CALL e%SetStopOnError(math%yes)
  CALL e%InitCounter()

END PROGRAM main
