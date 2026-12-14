!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display writes the plot engine name to a unit

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PLPlot_) :: plt

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()

! Test 1: Display to stdout runs
BLOCK
  CALL plt%Display(msg="plot: ")
  CALL OK(.TRUE., "Display to stdout")
END BLOCK

! Test 2: the text written to a unit names the PLPLOT engine
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL :: found

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL plt%Display(msg="plot: ", unitno=unitno)
  REWIND (unitno)
  found = .FALSE.
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    IF (INDEX(line, "PLPLOT") .GT. 0) found = .TRUE.
  END DO readloop
  CLOSE (unitno)
  CALL OK(found, "Display writes PLPLOT")
END BLOCK

CALL plt%DEALLOCATE()
END PROGRAM main
