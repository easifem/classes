!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetIterationNumber method of IterationData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(iterationNumber=0_I4B)

! Test 1: SetIterationNumber stores the value
BLOCK
  CALL obj%SetIterationNumber(12_I4B)
  CALL OK(obj%iterationNumber .EQ. 12, "SetIterationNumber: value stored")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
