!> author: Shion Shimizu
! date: 2026-12-17
! summary: Display the settings of the gnuplot options
!
! The tests write the display output to a text file and check that:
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
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_2_out.txt"
TYPE(GnuPlotOpt_) :: obj
TYPE(String), ALLOCATABLE :: lines(:)

CALL e%SetQuietMode(math%yes)

! Test 1: an object without settings
BLOCK
  CALL Capture("empty")
  CALL OK(HasText("useDefaultTerm"), "empty: useDefaultTerm")
  CALL OK(.NOT. HasText("title"), "empty: no title")
  CALL OK(.NOT. HasText("limits"), "empty: no limits")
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

  CALL Capture("full")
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
END BLOCK

CONTAINS

!> Displays obj in a text file and reads the file into lines
SUBROUTINE Capture(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg, unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)
END SUBROUTINE Capture

!> True if a line of the displayed text contains text
FUNCTION HasText(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  INTEGER(I4B) :: ii

  ans = .FALSE.
  IF (.NOT. ALLOCATED(lines)) RETURN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), text) .GT. 0) ans = .TRUE.
  END DO
END FUNCTION HasText

END PROGRAM main
