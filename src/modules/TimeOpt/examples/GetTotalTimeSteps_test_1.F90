!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing GetTotalTimeSteps method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
IMPLICIT NONE

TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default total number of time steps is one
BLOCK
  CALL OK(obj%GetTotalTimeSteps() .EQ. 1, "GetTotalTimeSteps default")
END BLOCK

! Test 2: total number of time steps set by SetParam
BLOCK
  CALL obj%SetParam(totalTimeSteps=100)
  CALL OK(obj%GetTotalTimeSteps() .EQ. 100, &
          "GetTotalTimeSteps after SetParam")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
