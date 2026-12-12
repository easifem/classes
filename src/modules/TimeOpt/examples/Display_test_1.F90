!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing Display method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
IMPLICIT NONE

TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam(totalTimeSteps=4, dt=0.25_DFP, startTime=0.0_DFP, &
                  endTime=1.0_DFP)

! Test 1: display on standard output
BLOCK
  CALL obj%Display("TimeOpt on stdout:")
  CALL OK(.TRUE., "Display to stdout")
END BLOCK

! Test 2: display to a file unit; first line is the message
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("TimeOpt on unit", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
  CLOSE (unitno)
  CALL OK(ios .EQ. 0 .AND. INDEX(line, "TimeOpt on unit") .GT. 0, &
          "Display writes message to unitno")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
