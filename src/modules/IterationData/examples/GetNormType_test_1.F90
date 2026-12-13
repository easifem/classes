!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNormType method of IterationData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetNormType returns the value given to Initiate
BLOCK
  CALL obj%Initiate(normType=TypeConvergenceOpt%normL1)
  CALL OK(obj%GetNormType() .EQ. TypeConvergenceOpt%normL1, &
          "GetNormType: L1")
END BLOCK

! Test 2: another norm
BLOCK
  CALL obj%Initiate(normType=TypeConvergenceOpt%normInfinity)
  CALL OK(obj%GetNormType() .EQ. TypeConvergenceOpt%normInfinity, &
          "GetNormType: Infinity")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
