!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing GetCurrentTimeStep method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
IMPLICIT NONE

TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default current time step is one
BLOCK
  CALL OK(obj%GetCurrentTimeStep() .EQ. 1, "GetCurrentTimeStep default")
END BLOCK

! Test 2: current time step set by SetParam
BLOCK
  CALL obj%SetParam(currentTimeStep=6)
  CALL OK(obj%GetCurrentTimeStep() .EQ. 6, &
          "GetCurrentTimeStep after SetParam")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
