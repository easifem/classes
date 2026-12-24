!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing plot1 (plot of up to four x-y curves) of GnuPlot_
!
! plot(x1, y1, ls1, axes1, x2, y2, ...) writes one plot command with
! one inline data set ("-") for each curve. Each data set ends with a
! line "e". Pass the curves in order: x1-y1, then x2-y2, and so on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plot1"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 1.0_DFP, 4.0_DFP]
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

! Test 1: one curve
BLOCK
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  CALL obj%plot(x1=x, y1=y, ls1="w l")
  CALL OK(.NOT. obj%pltfile%IsOpen(), "one curve: file closed")
  CALL OK(CountLine(fname//".plt", 'plot "-" w l') .EQ. 1, &
          "one curve: plot command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 1, &
          "one curve: one data set")

  line = LineAfter(fname//".plt", 'plot "-" w l', 3)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [2.0_DFP, 4.0_DFP]) .LT. tol), &
          "one curve: last data row")
END BLOCK

! Test 2: two curves, the second on the x1y2 axes
BLOCK
  CALL obj%plot(x1=x, y1=y, ls1="w l", &
                x2=x, y2=2.0_DFP * y, ls2="w p", axes2="x1y2")
  CALL OK(CountLine(fname//".plt", 'plot "-" w l \') .EQ. 1, &
          "two curves: first command")
  CALL OK(CountLine(fname//".plt", ', "-" w p axes x1y2') .EQ. 1, &
          "two curves: second command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 2, &
          "two curves: two data sets")
END BLOCK

! Test 3: four curves
BLOCK
  CALL obj%plot(x1=x, y1=y, x2=x, y2=y, x3=x, y3=y, x4=x, y4=y)
  ! without ls, the command ends with a blank: 'plot "-" ' + ' \'
  CALL OK(CountLine(fname//".plt", 'plot "-"  \') .EQ. 1, &
          "four curves: first command")
  CALL OK(CountLine(fname//".plt", ', "-"  \') .EQ. 2, &
          "four curves: middle commands")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 4, &
          "four curves: four data sets")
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

!> The line that comes offset lines after the first line equal to text
FUNCTION LineAfter(filepath, text, offset) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B), INTENT(IN) :: offset
  CHARACTER(1024) :: ans
  INTEGER(I4B) :: unitno, ios, irow
  LOGICAL(LGT) :: isok

  ans = ""
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) ans
    IF (ios .NE. 0) EXIT
    isok = TRIM(ADJUSTL(ans)) .EQ. TRIM(ADJUSTL(text))
    IF (isok) EXIT
  END DO
  DO irow = 1, offset
    READ (unitno, "(A)", IOSTAT=ios) ans
  END DO
  CLOSE (unitno)
END FUNCTION LineAfter

END PROGRAM main
