!> author: Shion Shimizu
! date: 2026-12-17
! summary: Display the state and settings of GnuPlot_
!
! The tests write the display output to a scratch unit and check that
! it shows the message, the state of the script file and the options.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_display1"
TYPE(GnuPlot_) :: obj
INTEGER(I4B) :: unitno

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
CALL obj%SetTitle("my title")

! Test 1: before the plot
BLOCK
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("my plot", unitno=unitno)
  CALL OK(HasText("my plot"), "closed: message")
  CALL OK(HasText("isInitiated: F"), "closed: isInitiated")
  CALL OK(HasText("script file is open: F"), "closed: script file")
  CALL OK(HasText("filename: "//fname), "closed: filename")
  CALL OK(HasText("title: my title"), "closed: title")
  CLOSE (unitno)
END BLOCK

! Test 2: with an open script
BLOCK
  CALL obj%Initiate()
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("my plot", unitno=unitno)
  CALL OK(HasText("isInitiated: T"), "open: isInitiated")
  CALL OK(HasText("script file is open: T"), "open: script file")
  CLOSE (unitno)
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

!> True if a line of the scratch unit contains text
FUNCTION HasText(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  REWIND (unitno)
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, text) .GT. 0) ans = .TRUE.
  END DO readLines
END FUNCTION HasText

END PROGRAM main
