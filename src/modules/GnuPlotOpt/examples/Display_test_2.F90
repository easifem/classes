!> author: Shion Shimizu
! date: 2026-12-17
! summary: Display the settings of the gnuplot options
!
! The tests write the display output to a scratch unit and check that:
!
! - it shows the main settings, labels and ticks,
! - it leaves out labels and limits that are not set.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj
INTEGER(I4B) :: unitno

CALL e%SetQuietMode(math%yes)

! Test 1: an object without settings
BLOCK
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("empty", unitno=unitno)
  CALL OK(HasText("useDefaultTerm"), "empty: useDefaultTerm")
  CALL OK(.NOT. HasText("title"), "empty: no title")
  CALL OK(.NOT. HasText("limits"), "empty: no limits")
  CLOSE (unitno)
END BLOCK

! Test 2: an object with settings
BLOCK
  CALL obj%SetFilename("my_plot")
  CALL obj%SetOutput("my_plot.png")
  CALL obj%SetCommandLine("gnuplot -p")
  CALL obj%SetTerm(termType="pngcairo", termSize=[800, 600])
  CALL obj%SetOptions(String("set grid;set key left"))
  CALL obj%SetScripts(String("plot sin(x)"))
  CALL obj%SetTitle("my title")
  CALL obj%SetXLabel("time")
  CALL obj%SetXScale("log", logBase=2)
  CALL obj%SetYLim([0.0_DFP, 1.0_DFP])

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("full", unitno=unitno)
  CALL OK(HasText("full"), "full: message")
  CALL OK(HasText("filename: my_plot"), "full: filename")
  CALL OK(HasText("output: my_plot.png"), "full: output")
  CALL OK(HasText("commandline: gnuplot -p"), "full: commandline")
  CALL OK(HasText("termType: pngcairo"), "full: termType")
  CALL OK(HasText("termSize: 800, 600"), "full: termSize")
  CALL OK(HasText("options(2): set key left"), "full: options(2)")
  CALL OK(HasText("scripts(1): plot sin(x)"), "full: scripts(1)")
  CALL OK(HasText("title: my title"), "full: title")
  CALL OK(HasText("x label: time"), "full: x label")
  CALL OK(HasText("x scale: log, base 2"), "full: x scale")
  CALL OK(.NOT. HasText("x limits"), "full: no x limits")
  CALL OK(HasText("y limits: "), "full: y limits")
  CLOSE (unitno)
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
