!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Set and query the verbose mode of the exception handler
!
! The verbose flag of an exception type decides if its messages go to
! the log file. SetVerboseMode has three forms: one flag for all
! types, a flag for one exception code, and an array of flags.
! IsVerboseMode returns the flag of all types or of one code.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_FATAL_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  ! Test 1: one flag for all exception types
  BLOCK
    CALL e%SetVerboseMode(math%yes)
    CALL OK(e%IsVerboseMode(), "IsVerboseMode: all verbose")
    CALL e%SetVerboseMode(math%no)
    CALL OK(.NOT. e%IsVerboseMode(EXCEPTION_ERROR), &
            "SetVerboseMode: error not verbose")
  END BLOCK

  ! Test 2: flag for one exception code
  BLOCK
    CALL e%SetVerboseMode(math%yes)
    CALL e%SetVerboseMode(EXCEPTION_DEBUG, math%no)
    CALL OK(.NOT. e%IsVerboseMode(EXCEPTION_DEBUG), &
            "SetVerboseMode: debug not verbose")
    CALL OK(e%IsVerboseMode(EXCEPTION_WARNING), &
            "SetVerboseMode: warning still verbose")
    CALL OK(.NOT. e%IsVerboseMode(), "IsVerboseMode: not all verbose")
  END BLOCK

  ! Test 3: array of flags, in the order of the exception codes
  BLOCK
    CALL e%SetVerboseMode([math%no, math%yes, math%yes, math%yes])
    CALL OK(e%IsVerboseMode(EXCEPTION_DEBUG), &
            "SetVerboseMode: array, debug verbose")
    CALL OK(e%IsVerboseMode(EXCEPTION_WARNING), &
            "SetVerboseMode: array, warning verbose")
  END BLOCK

  ! Test 4: a code out of range returns false
  BLOCK
    CALL OK(.NOT. e%IsVerboseMode(EXCEPTION_FATAL_ERROR), &
            "IsVerboseMode: fatal error code out of range")
  END BLOCK

END PROGRAM main
