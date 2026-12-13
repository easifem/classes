!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Stop the program only when asked
!
! ExceptionStop(.TRUE.) stops the program with code 666 (or aborts
! MPI). ExceptionStop(.FALSE.) returns and does nothing.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: ExceptionStop
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CALL e%SetQuietMode(math%yes)

  ! Test 1: the program goes on
  BLOCK
    CALL ExceptionStop(math%no)
    CALL OK(.TRUE., "ExceptionStop: no stop")
  END BLOCK

END PROGRAM main
