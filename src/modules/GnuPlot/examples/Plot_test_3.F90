!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing plot3 (columns of x against columns of y) of GnuPlot_
!
! plot(xmat, ymat, lspec) plots column j of ymat against column j of
! xmat. xmat and ymat must have the same shape. lspec holds one line
! specification per curve, separated by ";".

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

CHARACTER(*), PARAMETER :: fname = "gp_plot3"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj
REAL(DFP) :: xmat(3, 2), ymat(3, 2)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

DO ii = 1, 3
  xmat(ii, 1) = REAL(ii, DFP)
  xmat(ii, 2) = 10.0_DFP + REAL(ii, DFP)
  ymat(ii, 1) = 2.0_DFP * xmat(ii, 1)
  ymat(ii, 2) = -xmat(ii, 2)
END DO

! Test 1: two curves with their own specification
BLOCK
  TYPE(String) :: lspec
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  lspec = "w l;w p"
  CALL obj%plot(xmat=xmat, ymat=ymat, lspec=lspec)
  CALL OK(CountLine(fname//".plt", 'plot "-" w l \') .EQ. 1, &
          "first command")
  CALL OK(CountLine(fname//".plt", ', "-" w p') .EQ. 1, &
          "second command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 2, "two data sets")

  ! first row of the second data set is (11, -11)
  line = LineAfter(fname//".plt", ', "-" w p', 5)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [11.0_DFP, -11.0_DFP]) .LT. tol), &
          "first row of the second curve")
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
