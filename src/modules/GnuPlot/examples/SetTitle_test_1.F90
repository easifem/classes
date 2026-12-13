!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetTitle, SetXLabel, SetX2Label, SetYLabel,
! SetY2Label, SetZLabel, SetCBLabel and SetAxisLabel of GnuPlot_
!
! Each method stores the text, color, font and rotation of a label.
! WritePlotSetup then writes `set title "..."` or
! `set <axis>label "..."` with the given options.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_settitle"
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: SetTitle with all options
BLOCK
  CALL obj%SetTitle("My plot", color="red", fontSize=14, &
                    fontName="Arial", rotate=0)
  CALL OK(obj%opts%title%isConfigured, "SetTitle: isConfigured")
  CALL OK(obj%opts%title%text .EQ. "My plot", "SetTitle: text")
  CALL OK(obj%opts%title%color .EQ. "red", "SetTitle: color")
  CALL OK(obj%opts%title%fontname .EQ. "Arial", "SetTitle: fontName")
  CALL OK(obj%opts%title%fontsize .EQ. 14, "SetTitle: fontSize")
  CALL OK(obj%opts%title%rotate .EQ. 0, "SetTitle: rotate")
END BLOCK

! Test 2: one label setter for each axis
BLOCK
  CALL obj%SetXLabel("x")
  CALL obj%SetX2Label("x2")
  CALL obj%SetYLabel("y", rotate=90)
  CALL obj%SetY2Label("y2")
  CALL obj%SetZLabel("z")
  CALL obj%SetCBLabel("cb")
  CALL OK(obj%opts%xaxis%label%text .EQ. "x", "SetXLabel")
  CALL OK(obj%opts%x2axis%label%text .EQ. "x2", "SetX2Label")
  CALL OK(obj%opts%yaxis%label%rotate .EQ. 90, "SetYLabel: rotate")
  CALL OK(obj%opts%y2axis%label%text .EQ. "y2", "SetY2Label")
  CALL OK(obj%opts%zaxis%label%text .EQ. "z", "SetZLabel")
  CALL OK(obj%opts%cbAxis%label%text .EQ. "cb", "SetCBLabel")
END BLOCK

! Test 3: SetAxisLabel selects the axis by name
BLOCK
  CALL obj%SetAxisLabel(direction="X", label="time", color="blue")
  CALL OK(obj%opts%xaxis%label%text .EQ. "time", "SetAxisLabel: text")
  CALL OK(obj%opts%xaxis%label%color .EQ. "blue", "SetAxisLabel: color")
END BLOCK

! Test 4: an empty label is ignored
BLOCK
  CALL obj%SetZLabel("")
  CALL OK(obj%opts%zaxis%label%text .EQ. "z", "SetZLabel: empty ignored")
END BLOCK

! Test 5: lines written by WritePlotSetup
BLOCK
  CALL obj%Initiate()
  CALL obj%WritePlotSetup()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", &
                    'set title "My plot" tc "red" font "Arial,14"') &
          .EQ. 1, "title line")
  CALL OK(CountText(fname//".plt", 'set xlabel "time" tc "blue"') &
          .EQ. 1, "xlabel line")
  CALL OK(CountText(fname//".plt", 'rotate by 90') .EQ. 1, &
          "ylabel rotate")
  CALL OK(CountText(fname//".plt", 'set x2label "x2"') .EQ. 1, &
          "x2label line")
  CALL OK(CountText(fname//".plt", 'set y2label "y2"') .EQ. 1, &
          "y2label line")
  CALL OK(CountText(fname//".plt", 'set zlabel "z"') .EQ. 1, &
          "zlabel line")
  CALL OK(CountText(fname//".plt", 'set cblabel "cb"') .EQ. 1, &
          "cblabel line")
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
