!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate resets the start and end times to zero
!
! A new object has t1 = t2 = 0. Initiate sets t1 and t2 back to
! zero, so GetTime returns zero after it.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CPUTime_Class, ONLY: CPUTime_
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: DFP
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CPUTime_) :: obj

  CALL e%SetQuietMode(math%yes)

  ! Test 1: a new object starts at zero
  BLOCK
    CALL OK(obj%t1 .EQ. 0.0_DFP .AND. obj%t2 .EQ. 0.0_DFP, &
            "CPUTime_: default t1 = t2 = 0")
  END BLOCK

  ! Test 2: Initiate resets t1 and t2
  BLOCK
    obj%t1 = 1.5_DFP
    obj%t2 = 4.0_DFP
    CALL obj%Initiate()
    CALL OK(obj%t1 .EQ. 0.0_DFP .AND. obj%t2 .EQ. 0.0_DFP, &
            "Initiate: t1 = t2 = 0")
    CALL OK(obj%GetTime() .EQ. 0.0_DFP, "Initiate: GetTime = 0")
  END BLOCK

END PROGRAM main
