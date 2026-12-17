!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing plot1 of GnuPlot_ when the call skips a curve
!
! The tests give curves 1 and 3, then curves 1, 3 and 4. They check that
! the script holds one command and one data set for each given curve,
! also after a plot with four curves.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plot4"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 1.0_DFP, 4.0_DFP]

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: curves 1 and 3
BLOCK
  CALL obj%plot(x1=x, y1=y, ls1="w l", &
                x3=x, y3=2.0_DFP * y, ls3="w p")
  CALL OK(CountLine(fname//".plt", 'plot "-" w l \') .EQ. 1, &
          "curves 1, 3: first command")
  CALL OK(CountLine(fname//".plt", ', "-" w p') .EQ. 1, &
          "curves 1, 3: second command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 2, &
          "curves 1, 3: two data sets")
END BLOCK

! Test 2: curves 1, 3 and 4, after a plot with four curves
BLOCK
  CALL obj%plot(x1=x, y1=y, ls1="w l", x2=x, y2=y, ls2="lw 2", &
                x3=x, y3=y, ls3="lw 3", x4=x, y4=y, ls4="lw 4")
  CALL obj%plot(x1=x, y1=y, ls1="w l", &
                x3=x, y3=y, ls3="w p", x4=x, y4=y, ls4="w lp")
  CALL OK(CountLine(fname//".plt", ', "-" w p \') .EQ. 1, &
          "curves 1, 3, 4: second command")
  CALL OK(CountLine(fname//".plt", ', "-" w lp') .EQ. 1, &
          "curves 1, 3, 4: third command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 3, &
          "curves 1, 3, 4: three data sets")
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
