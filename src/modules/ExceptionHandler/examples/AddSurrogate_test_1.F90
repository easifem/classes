!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Surrogate and assignment on handlers declared by the user
!
! This test declares its own handlers of type `ExceptionHandler_`.
! It sets a surrogate with AddSurrogate, reads it with GetSurrogate,
! copies its state with CopyFromSurrogate and copies a handler with `=`.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: ASSIGNMENT(=)
  USE ExceptionHandler_Class, ONLY: CopyFromSurrogate
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE ExceptionHandler_Class, ONLY: ExceptionHandler_
  USE ExceptionHandler_Class, ONLY: ExceptionHandlerPointer_
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(ExceptionHandler_), TARGET :: master
  TYPE(ExceptionHandler_) :: child, copy
  CLASS(ExceptionHandler_), POINTER :: ptr => NULL()
  TYPE(ExceptionHandlerPointer_) :: handlers(2)

  CALL master%SetQuietMode(math%yes)
  CALL master%SetStopOnError(math%no)
  CALL master%SetCounter(EXCEPTION_WARNING, 4_I4B)

  CALL child%AddSurrogate(master)

  ! Test 1: child reads the counter of its surrogate
  BLOCK
    CALL OK(child%GetCounter(EXCEPTION_WARNING) == 4, &
            "AddSurrogate: child uses surrogate counter")
  END BLOCK

  ! Test 2: GetSurrogate returns the surrogate
  BLOCK
    CALL child%GetSurrogate(ptr)
    CALL OK(ASSOCIATED(ptr), "GetSurrogate: pointer is associated")
    CALL OK(ptr%GetCounter(EXCEPTION_WARNING) == 4, &
            "GetSurrogate: pointer sees surrogate counter")
  END BLOCK

  ! Test 3: CopyFromSurrogate copies the state and drops the link
  BLOCK
    CALL CopyFromSurrogate(child)
    CALL child%GetSurrogate(ptr)
    CALL OK(.NOT. ASSOCIATED(ptr), &
            "CopyFromSurrogate: surrogate removed")
    CALL OK(.NOT. child%IsStopOnError(), &
            "CopyFromSurrogate: stop-on-error copied")
    CALL child%SetCounter(EXCEPTION_WARNING, 1_I4B)
    CALL OK(child%GetCounter(EXCEPTION_WARNING) == 1, &
            "CopyFromSurrogate: child has own counter")
    CALL OK(master%GetCounter(EXCEPTION_WARNING) == 4, &
            "CopyFromSurrogate: master counter unchanged")
  END BLOCK

  ! Test 4: assignment copies the counters and settings
  BLOCK
    copy = master
    CALL OK(copy%GetCounter(EXCEPTION_WARNING) == 4, &
            "ASSIGNMENT(=): counter copied")
    CALL OK(.NOT. copy%IsStopOnError(), &
            "ASSIGNMENT(=): stop-on-error copied")
  END BLOCK

  ! Test 5: ExceptionHandlerPointer_ holds pointers to handlers
  BLOCK
    handlers(1)%ptr => master
    CALL OK(ASSOCIATED(handlers(1)%ptr, master), &
            "ExceptionHandlerPointer_: pointer set")
    CALL OK(.NOT. ASSOCIATED(handlers(2)%ptr), &
            "ExceptionHandlerPointer_: default is null")
  END BLOCK

END PROGRAM main
