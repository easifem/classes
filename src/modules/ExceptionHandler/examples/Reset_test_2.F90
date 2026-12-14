!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Reset restores the default quiet and verbose flags
!
! After Reset, quiet mode is off and verbose mode is on for every
! exception type, as in a new handler. This includes EXCEPTION_DEBUG.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)
  CALL e%SetVerboseMode(math%no)

  CALL e%Reset()

  ! Test 1: quiet mode is off for every type
  BLOCK
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_INFORMATION), &
            "Reset: information not quiet")
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_WARNING), &
            "Reset: warning not quiet")
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_DEBUG), &
            "Reset: debug not quiet")
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_ERROR), &
            "Reset: error not quiet")
  END BLOCK

  ! Test 2: verbose mode is on for every type
  BLOCK
    CALL OK(e%IsVerboseMode(EXCEPTION_INFORMATION), &
            "Reset: information verbose")
    CALL OK(e%IsVerboseMode(EXCEPTION_WARNING), &
            "Reset: warning verbose")
    CALL OK(e%IsVerboseMode(EXCEPTION_DEBUG), "Reset: debug verbose")
    CALL OK(e%IsVerboseMode(EXCEPTION_ERROR), "Reset: error verbose")
  END BLOCK

  CALL e%SetQuietMode(math%yes)

END PROGRAM main
