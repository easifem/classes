!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing multiplot of GnuPlot_
!
! multiplot([nrow, ncol]) opens the script and writes
! `set multiplot layout nrow, ncol`. The next nrow*ncol plots go into
! the same script. The last one writes `unset multiplot` and closes
! the script.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_multiplot"
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

! Test 1: multiplot opens the script
BLOCK
  CALL obj%multiplot([1, 2])
  CALL OK(obj%opts%setMultiplot, "multiplot: setMultiplot")
  CALL OK(obj%pltfile%IsOpen(), "multiplot: script open")
END BLOCK

! Test 2: first plot keeps the script open
BLOCK
  CALL obj%plot(x1=x, y1=x, ls1="w l")
  CALL OK(obj%pltfile%IsOpen(), "first plot: script still open")
END BLOCK

! Test 3: second (last) plot closes the script
BLOCK
  CALL obj%plot(x1=x, y1=-x, ls1="w p")
  CALL OK(.NOT. obj%pltfile%IsOpen(), "last plot: script closed")
  CALL OK(.NOT. obj%opts%setMultiplot, "last plot: multiplot off")
END BLOCK

! Test 4: content of the script
BLOCK
  CALL OK(CountLine(fname//".plt", "set multiplot layout 1, 2") .EQ. 1, &
          "script: layout")
  CALL OK(CountLine(fname//".plt", 'plot $data1 w l') .EQ. 1, &
          "script: first plot")
  CALL OK(CountLine(fname//".plt", 'plot $data1 w p') .EQ. 1, &
          "script: second plot")
  CALL OK(CountLine(fname//".plt", "unset multiplot") .EQ. 1, &
          "script: unset multiplot")
END BLOCK

CONTAINS

!> Number of lines of file filepath equal to text (trailing blanks and
! leading blanks are ignored)
FUNCTION CountLine(filepath, text) RESULT(ans)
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
    isok = TRIM(ADJUSTL(line)) .EQ. TRIM(ADJUSTL(text))
    IF (isok) ans = ans + 1
  END DO
  CLOSE (unitno)
END FUNCTION CountLine

END PROGRAM main
