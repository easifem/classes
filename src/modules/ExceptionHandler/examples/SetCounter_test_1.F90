!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Set and get the exception counters
!
! SetCounter sets all counters from an array of size EXCEPTION_SIZE,
! or one counter by exception code. Negative values are stored as 0.
! GetCounterAll returns all counters; GetCounter returns one, or -1
! for an unknown code.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_FATAL_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE ExceptionHandler_Class, ONLY: EXCEPTION_SIZE
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  ! Test 1: set all counters
  BLOCK
    INTEGER(I4B) :: counter(EXCEPTION_SIZE)
    CALL e%SetCounter([1, 2, 3, 4, 5])
    counter = e%GetCounterAll()
    CALL OK(ALL(counter == [1, 2, 3, 4, 5]), "SetCounter: all counters")
    CALL OK(e%GetCounter(EXCEPTION_INFORMATION) == 1 .AND. &
            e%GetCounter(EXCEPTION_WARNING) == 2 .AND. &
            e%GetCounter(EXCEPTION_DEBUG) == 3 .AND. &
            e%GetCounter(EXCEPTION_ERROR) == 4 .AND. &
            e%GetCounter(EXCEPTION_FATAL_ERROR) == 5, &
            "GetCounter: each code")
  END BLOCK

  ! Test 2: negative values become zero
  BLOCK
    CALL e%SetCounter([-1, 2, -3, 4, 5])
    CALL OK(ALL(e%GetCounterAll() == [0, 2, 0, 4, 5]), &
            "SetCounter: negative values")
  END BLOCK

  ! Test 3: set one counter
  BLOCK
    CALL e%SetCounter(EXCEPTION_WARNING, 7)
    CALL OK(e%GetCounter(EXCEPTION_WARNING) == 7, &
            "SetCounter: one counter")
    CALL e%SetCounter(EXCEPTION_ERROR, -2)
    CALL OK(e%GetCounter(EXCEPTION_ERROR) == 0, &
            "SetCounter: one counter, negative value")
  END BLOCK

  ! Test 4: unknown code
  BLOCK
    CALL OK(e%GetCounter(99) == -1, "GetCounter: unknown code")
  END BLOCK

  CALL e%InitCounter()

END PROGRAM main
