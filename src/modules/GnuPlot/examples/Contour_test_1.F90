!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing contour1 and contour2 of GnuPlot_
!
! - contour(x, y, z) takes the grid as three matrices (contour1).
! - contour(x, y, z) with vectors x and y builds the grid from them;
!   z(i, j) is the value at (x(i), y(j)) (contour2).
!
! Both write the data block $xyz, switch on contour lines in map view,
! set the contour levels from obj%opts%splotOpts and call splot.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_contour"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj
REAL(DFP) :: xv(3), yv(2), z(3, 2)
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

xv = [0.0_DFP, 1.0_DFP, 2.0_DFP]
yv = [0.0_DFP, 1.0_DFP]
DO jj = 1, 2
  DO ii = 1, 3
    z(ii, jj) = xv(ii) * yv(jj)
  END DO
END DO

! Test 1: contour2 (vectors x and y), default levels
BLOCK
  REAL(DFP) :: row(3)
  CHARACTER(1024) :: line

  CALL obj%contour(x=xv, y=yv, z=z, lspec="w l")
  CALL OK(CountLine(fname//".plt", "$xyz << EOD") .EQ. 1, &
          "contour2: data block")
  CALL OK(CountLine(fname//".plt", "set contour base") .EQ. 1, &
          "contour2: contour base")
  CALL OK(CountLine(fname//".plt", "set view map") .EQ. 1, &
          "contour2: map view")
  CALL OK(CountLine(fname//".plt", "set cntrparam levels 10") .EQ. 1, &
          "contour2: default levels")
  CALL OK(CountLine(fname//".plt", "splot $xyz w l") .EQ. 1, &
          "contour2: splot command")
  CALL OK(CountText(fname//".plt", "set contourfill") .EQ. 0, &
          "contour2: no fill")

  ! rows: (0,0,0), (1,0,0), (2,0,0), blank, (0,1,0), (1,1,1), ...
  line = LineAfter(fname//".plt", "$xyz << EOD", 6)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [1.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
          "contour2: grid point (2, 2)")
END BLOCK

! Test 2: contour1 (matrices), discrete levels, fill and palette
BLOCK
  REAL(DFP) :: xm(3, 2), ym(3, 2)

  DO jj = 1, 2
    xm(:, jj) = xv
    ym(:, jj) = yv(jj)
  END DO

  obj%opts%splotOpts%discreteLevel = .TRUE.
  obj%opts%splotOpts%levels = [0.5_DFP, 1.5_DFP]

  CALL obj%contour(x=xm, y=ym, z=z, paletteName="dark2", fill=.TRUE.)
  CALL OK(CountText(fname//".plt", "set cntrparam levels discrete") &
          .EQ. 1, "contour1: discrete levels")
  CALL OK(CountLine(fname//".plt", "set contourfill cbtics") .EQ. 1, &
          "contour1: fill")
  CALL OK(CountText(fname//".plt", "set palette defined") .EQ. 1, &
          "contour1: palette")
  CALL OK(CountLine(fname//".plt", "splot $xyz") .EQ. 1, &
          "contour1: splot without lspec")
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
