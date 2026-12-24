!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing plot2 (one x vector, columns of y) of GnuPlot_
!
! plot(xv, ymat, lspec) plots each column of ymat against xv.
! lspec holds one line specification per curve, separated by ";".
! When there are fewer specifications than curves they are reused
! in turn.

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

CHARACTER(*), PARAMETER :: fname = "gp_plot2"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj
REAL(DFP) :: xv(4), ymat(4, 3)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

DO ii = 1, 4
  xv(ii) = REAL(ii - 1, DFP)
  ymat(ii, 1) = xv(ii)
  ymat(ii, 2) = xv(ii)**2
  ymat(ii, 3) = xv(ii)**3
END DO

! Test 1: one specification for each curve
BLOCK
  TYPE(String) :: lspec
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  lspec = 'w l t "x";w l t "x^2";w p t "x^3"'
  CALL obj%plot(xv=xv, ymat=ymat, lspec=lspec)
  CALL OK(CountLine(fname//".plt", 'plot "-" w l t "x" \') .EQ. 1, &
          "lspec: first command")
  CALL OK(CountLine(fname//".plt", ', "-" w l t "x^2" \') .EQ. 1, &
          "lspec: second command")
  CALL OK(CountLine(fname//".plt", ', "-" w p t "x^3"') .EQ. 1, &
          "lspec: third command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 3, "lspec: three data sets")

  ! the last row of the third data set is (3, 27)
  line = LineAfter(fname//".plt", ', "-" w p t "x^3"', 14)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [3.0_DFP, 27.0_DFP]) .LT. tol), &
          "lspec: last data row")
END BLOCK

! Test 2: one specification reused for all curves
BLOCK
  TYPE(String) :: lspec

  lspec = "w lp"
  CALL obj%plot(xv=xv, ymat=ymat, lspec=lspec)
  CALL OK(CountLine(fname//".plt", ', "-" w lp \') .EQ. 1, &
          "reused lspec: middle command")
  CALL OK(CountLine(fname//".plt", ', "-" w lp') .EQ. 1, &
          "reused lspec: last command")
END BLOCK

! Test 3: without lspec every curve gets notitle
BLOCK
  CALL obj%plot(xv=xv, ymat=ymat(:, 1:2))
  CALL OK(CountLine(fname//".plt", 'plot "-" notitle \') .EQ. 1, &
          "no lspec: first command")
  CALL OK(CountLine(fname//".plt", ', "-" notitle') .EQ. 1, &
          "no lspec: last command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 2, "no lspec: two data sets")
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
