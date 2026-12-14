!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the gnuplot options
!
! The test writes the display output to a scratch unit and checks
! that the message is written.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the message is written to the unit
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL :: found

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("my gnuplot options", unitno=unitno)
  REWIND (unitno)

  found = .FALSE.
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "my gnuplot options") .GT. 0) found = .TRUE.
  END DO readLines
  CLOSE (unitno)

  CALL OK(found, "Display: message written")
END BLOCK

END PROGRAM main
