!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing WritePlotSetup of GnuPlot_
!
! WritePlotSetup writes the settings stored in obj%opts: data style,
! options, title, axis labels and axis ranges or scales. Only the
! configured settings are written. The script file must be open
! (call Initiate first).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_writeplotsetup"
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")
CALL obj%SetUseDefaultPreset(.FALSE.)

! Test 1: nothing configured, only the section comments
BLOCK
  CALL obj%Initiate()
  CALL obj%WritePlotSetup()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set title") .EQ. 0, "no title")
  CALL OK(CountText(fname//".plt", 'label "') .EQ. 0, "no labels")
  CALL OK(CountText(fname//".plt", "range [") .EQ. 0, "no ranges")
  CALL OK(CountText(fname//".plt", "# options") .EQ. 0, "no options")
END BLOCK

! Test 2: data style, options, title, label and range
BLOCK
  TYPE(String) :: astr

  obj%opts%plotOpts%dataStyle = "points"
  astr = "set grid"
  CALL obj%SetOptions(astr)
  CALL obj%SetTitle("Title")
  CALL obj%SetYLabel("u")
  CALL obj%SetYLim([0.0_DFP, 1.0_DFP])

  CALL obj%Initiate()
  CALL obj%WritePlotSetup()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set style data points") .EQ. 1, &
          "data style")
  CALL OK(CountText(fname//".plt", "set grid") .EQ. 1, "option")
  CALL OK(CountText(fname//".plt", 'set title "Title"') .EQ. 1, "title")
  CALL OK(CountText(fname//".plt", 'set ylabel "u"') .EQ. 1, "y label")
  CALL OK(CountText(fname//".plt", "set yrange [") .EQ. 1, "y range")
  CALL OK(CountText(fname//".plt", "set xrange [") .EQ. 0, "no x range")
END BLOCK

CONTAINS

!> Number of lines of file filepath that contain text
FUNCTION CountText(filepath, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  CHARACTER(1024) :: line
  INTEGER(I4B) :: unitno, ios
  LOGICAL(LGT) :: isok

  ans = 0
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    isok = INDEX(line, text) .GT. 0
    IF (isok) ans = ans + 1
  END DO
  CLOSE (unitno)
END FUNCTION CountText

END PROGRAM main
