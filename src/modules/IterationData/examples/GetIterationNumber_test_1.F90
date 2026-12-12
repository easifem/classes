!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetIterationNumber method of IterationData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: value given to Initiate
BLOCK
  CALL obj%Initiate(iterationNumber=4_I4B)
  CALL OK(obj%GetIterationNumber() .EQ. 4, &
          "GetIterationNumber: value from Initiate")
END BLOCK

! Test 2: value given to SetIterationNumber
BLOCK
  CALL obj%SetIterationNumber(7_I4B)
  CALL OK(obj%GetIterationNumber() .EQ. 7, &
          "GetIterationNumber: value from SetIterationNumber")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
