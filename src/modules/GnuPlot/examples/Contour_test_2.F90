!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing contour3 (two contour data sets) of GnuPlot_
!
! contour(x1, y1, z1, x2, y2, z2, lspec1, lspec2) writes two data
! blocks, $xyz1 and $xyz2, and starts the splot command with the
! first one.
!
! This test checks only the data blocks and the first splot line. See
! the notes of contour3 for the second line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_contour3"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj
REAL(DFP) :: x(2, 2), y(2, 2), z1(2, 2), z2(2, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

x = RESHAPE([0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
y = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP], [2, 2])
z1 = x + y
z2 = x - y

! Test 1: two data blocks and the first splot line
BLOCK
  REAL(DFP) :: row(3)
  CHARACTER(1024) :: line

  CALL obj%contour(x1=x, y1=y, z1=z1, x2=x, y2=y, z2=z2, &
                   lspec1="w l", lspec2="w l dt 2")
  CALL OK(CountLine(fname//".plt", "$xyz1 << EOD") .EQ. 1, &
          "first data block")
  CALL OK(CountLine(fname//".plt", "$xyz2 << EOD") .EQ. 1, &
          "second data block")
  CALL OK(CountLine(fname//".plt", "splot $xyz1 w l, \") .EQ. 1, &
          "first splot line")

  ! last point of the second block is (1, 1, 0)
  line = LineAfter(fname//".plt", "$xyz2 << EOD", 5)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [1.0_DFP, 1.0_DFP, 0.0_DFP]) .LT. tol), &
          "second data block: last point")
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
