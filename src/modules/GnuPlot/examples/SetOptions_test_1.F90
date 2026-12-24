!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetOptions, SetScripts and RunScript of GnuPlot_
!
! SetOptions and SetScripts split a string at ";" into gnuplot
! commands. Options are written by every plot method (through
! WritePlotSetup). Scripts are written only by RunScript.
!
! Always pass reset to SetScripts (see the notes of SetScripts).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_setoptions"
TYPE(GnuPlot_) :: obj
TYPE(String) :: astr

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")
CALL obj%SetUseDefaultPreset(.FALSE.)

! Test 1: SetOptions replaces the options (reset is true by default)
BLOCK
  astr = "set grid;set key left"
  CALL obj%SetOptions(astr)
  CALL OK(SIZE(obj%opts%options) .EQ. 2, "SetOptions: two options")
  CALL OK(obj%opts%options(2)%chars() .EQ. "set key left", &
          "SetOptions: second option")
END BLOCK

! Test 2: SetOptions with reset=.FALSE. appends the options
BLOCK
  astr = "set size square"
  CALL obj%SetOptions(astr, reset=.FALSE.)
  CALL OK(SIZE(obj%opts%options) .EQ. 3, "SetOptions: appended")
  CALL OK(obj%opts%options(3)%chars() .EQ. "set size square", &
          "SetOptions: third option")
END BLOCK

! Test 3: SetScripts stores the script lines
BLOCK
  astr = "set samples 200;plot sin(x) w l"
  CALL obj%SetScripts(astr, reset=.TRUE.)
  CALL OK(SIZE(obj%opts%scripts) .EQ. 2, "SetScripts: two lines")
  astr = "replot cos(x) w l"
  CALL obj%SetScripts(astr, reset=.FALSE.)
  CALL OK(SIZE(obj%opts%scripts) .EQ. 3, "SetScripts: appended")
END BLOCK

! Test 4: RunScript writes the options and the scripts
BLOCK
  CALL obj%RunScript()
  CALL OK(.NOT. obj%pltfile%IsOpen(), "RunScript: file closed")
  CALL OK(CountText(fname//".plt", "set grid") .EQ. 1, &
          "RunScript: option 1")
  CALL OK(CountText(fname//".plt", "set size square") .EQ. 1, &
          "RunScript: option 3")
  CALL OK(CountText(fname//".plt", "set samples 200") .EQ. 1, &
          "RunScript: script 1")
  CALL OK(CountText(fname//".plt", "plot sin(x) w l") .EQ. 1, &
          "RunScript: script 2")
  CALL OK(CountText(fname//".plt", "replot cos(x) w l") .EQ. 1, &
          "RunScript: script 3")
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
