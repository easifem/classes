!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Set and query the quiet mode of the exception handler
!
! SetQuietMode has three forms: one flag for all exception types, a
! flag for one exception code, and an array of flags. IsQuietMode
! returns the flag of all types (true only if all are quiet) or of
! one exception code. Codes outside 1 to EXCEPTION_SIZE-1 are ignored.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_FATAL_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  ! Test 1: one flag for all exception types
  BLOCK
    CALL OK(e%IsQuietMode(), "IsQuietMode: all quiet")
    CALL OK(e%IsQuietMode(EXCEPTION_ERROR), "IsQuietMode: error quiet")
  END BLOCK

  ! Test 2: flag for one exception code
  BLOCK
    CALL e%SetQuietMode(EXCEPTION_WARNING, math%no)
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_WARNING), &
            "SetQuietMode: warning not quiet")
    CALL OK(e%IsQuietMode(EXCEPTION_INFORMATION), &
            "SetQuietMode: information still quiet")
    CALL OK(.NOT. e%IsQuietMode(), "IsQuietMode: not all quiet")
  END BLOCK

  ! Test 3: array of flags, in the order of the exception codes
  BLOCK
    CALL e%SetQuietMode([math%yes, math%yes, math%no, math%yes])
    CALL OK(e%IsQuietMode(EXCEPTION_WARNING), &
            "SetQuietMode: array, warning quiet")
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_DEBUG), &
            "SetQuietMode: array, debug not quiet")
  END BLOCK

  ! Test 4: a code out of range is ignored
  BLOCK
    CALL e%SetQuietMode(EXCEPTION_FATAL_ERROR, math%yes)
    CALL OK(.NOT. e%IsQuietMode(EXCEPTION_FATAL_ERROR), &
            "IsQuietMode: fatal error code out of range")
  END BLOCK

  CALL e%SetQuietMode(math%yes)

END PROGRAM main
