!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing UpdateTimeStep method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam(currentTimeStep=1, currentTime=0.0_DFP, dt=0.1_DFP)

! Test 1: one update adds one to the current time step
BLOCK
  CALL obj%UpdateTimeStep()
  CALL OK(obj%GetCurrentTimeStep() .EQ. 2, "UpdateTimeStep once")
END BLOCK

! Test 2: repeated updates
BLOCK
  INTEGER(I4B) :: ii

  DO ii = 1, 3
    CALL obj%UpdateTimeStep()
  END DO
  CALL OK(obj%GetCurrentTimeStep() .EQ. 5, "UpdateTimeStep three times")
END BLOCK

! Test 3: current time is not changed
BLOCK
  CALL OK(ABS(obj%GetCurrentTime()) .LT. tol, &
          "UpdateTimeStep keeps currentTime")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
