!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetMaxIter method of IterationData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetMaxIter returns the value given to Initiate
BLOCK
  CALL obj%Initiate(maxIter=25_I4B)
  CALL OK(obj%GetMaxIter() .EQ. 25, "GetMaxIter: value from Initiate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
