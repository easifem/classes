!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing surf (surface plot) of GnuPlot_
!
! surf(x, y, z, lspec, paletteName) writes the grid points to the data
! block $xyz, one grid column after another, with a blank line between
! the columns. Then it plots the block with splot.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_surf"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj
REAL(DFP) :: x(2, 3), y(2, 3), z(2, 3)
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! grid of 2 x 3 points with z = x + y
DO jj = 1, 3
  DO ii = 1, 2
    x(ii, jj) = REAL(ii, DFP)
    y(ii, jj) = REAL(jj, DFP)
    z(ii, jj) = x(ii, jj) + y(ii, jj)
  END DO
END DO

! Test 1: surface from x, y, z with a palette
BLOCK
  REAL(DFP) :: row(3)
  CHARACTER(1024) :: line

  CALL obj%surf(x=x, y=y, z=z, lspec="w pm3d", paletteName="jet")
  CALL OK(CountLine(fname//".plt", "$xyz << EOD") .EQ. 1, &
          "data block")
  CALL OK(CountLine(fname//".plt", "splot $xyz w pm3d") .EQ. 1, &
          "splot command")
  CALL OK(CountText(fname//".plt", "set palette defined") .EQ. 1, &
          "palette written")
  CALL OK(CountLine(fname//".plt", "set pm3d") .EQ. 1, "pm3d")

  ! rows: (1,1), (2,1), blank, (1,2), ...
  line = LineAfter(fname//".plt", "$xyz << EOD", 4)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "first point of the second grid column")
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
