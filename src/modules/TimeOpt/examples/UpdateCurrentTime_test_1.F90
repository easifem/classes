!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing UpdateCurrentTime method of TimeOpt class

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

CALL obj%SetParam(currentTimeStep=1, currentTime=1.0_DFP, dt=0.25_DFP)

! Test 1: one update adds dt to the current time
BLOCK
  CALL obj%UpdateCurrentTime()
  CALL OK(ABS(obj%GetCurrentTime() - 1.25_DFP) .LT. tol, &
          "UpdateCurrentTime once")
END BLOCK

! Test 2: repeated updates
BLOCK
  INTEGER(I4B) :: ii

  DO ii = 1, 3
    CALL obj%UpdateCurrentTime()
  END DO
  CALL OK(ABS(obj%GetCurrentTime() - 2.0_DFP) .LT. tol, &
          "UpdateCurrentTime three times")
END BLOCK

! Test 3: current time step is not changed
BLOCK
  CALL OK(obj%GetCurrentTimeStep() .EQ. 1, &
          "UpdateCurrentTime keeps currentTimeStep")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
