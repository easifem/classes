!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing plot3d (3D line plot) of GnuPlot_
!
! plot3d(x, y, z, lspec, paletteName) writes the points to the data
! block $xyz and plots it with splot. Without lspec the line is drawn
! "with lines". With paletteName the color palette is written and
! pm3d is switched on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plot3d"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [1.0_DFP, 0.0_DFP, -1.0_DFP]
REAL(DFP), PARAMETER :: z(3) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: x, y, z and a line specification
BLOCK
  REAL(DFP) :: row(3)
  CHARACTER(1024) :: line

  CALL obj%plot3d(x=x, y=y, z=z, lspec="w lp")
  CALL OK(CountLine(fname//".plt", "$xyz << EOD") .EQ. 1, &
          "xyz: data block")
  CALL OK(CountLine(fname//".plt", "EOD") .EQ. 1, "xyz: end of block")
  CALL OK(CountLine(fname//".plt", "splot $xyz w lp") .EQ. 1, &
          "xyz: splot command")
  line = LineAfter(fname//".plt", "$xyz << EOD", 2)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [1.0_DFP, 0.0_DFP, 0.5_DFP]) .LT. tol), &
          "xyz: second point")
END BLOCK

! Test 2: default line specification and a palette
BLOCK
  CALL obj%plot3d(x=x, y=y, z=z, paletteName="set1")
  CALL OK(CountLine(fname//".plt", "splot $xyz  with lines") .EQ. 1, &
          "palette: default lspec")
  CALL OK(CountText(fname//".plt", "set palette defined") .EQ. 1, &
          "palette: palette written")
  CALL OK(CountLine(fname//".plt", "set pm3d") .EQ. 1, &
          "palette: pm3d")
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
