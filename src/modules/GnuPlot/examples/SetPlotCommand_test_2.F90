!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing plots of GnuPlot_ with more than 20 curves
!
! The plot command of each curve is stored in obj%plotCommand, which
! grows with the number of curves. The tests draw 45 curves with:
!
! - plot(xv, ymat), with and without line specifications,
! - plot(xmat, ymat),
! - AddPlot, one call per curve,
!
! and check that the script has one plot command per curve.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_setplotcommand2"
TYPE(GnuPlot_) :: obj
INTEGER(I4B), PARAMETER :: ncurve = 45
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP) :: xmat(3, ncurve), ymat(3, ncurve)
INTEGER(I4B) :: jj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

DO jj = 1, ncurve
  xmat(:, jj) = x
  ymat(:, jj) = REAL(jj, DFP) * x
END DO

! Test 1: SetPlotCommand keeps the texts when the array grows
BLOCK
  CALL obj%SetPlotCommand(order=1, lspec="w l")
  CALL obj%SetPlotCommand(order=ncurve, lspec="w p")
  CALL OK(SIZE(obj%plotCommand) .GE. ncurve, "size of plotCommand")
  CALL OK(obj%plotCommand(1)%chars() .EQ. 'plot "-" w l', &
          "order 1 is kept")
  CALL OK(obj%plotCommand(ncurve)%chars() .EQ. ', "-" w p', &
          "order ncurve")
END BLOCK

! Test 2: plot(xv, ymat) without lspec
BLOCK
  CALL obj%plot(xv=x, ymat=ymat)
  CALL OK(CountText(fname//".plt", '"-"') .EQ. ncurve, &
          "plot2: one command per curve")
  CALL OK(CountLine(fname//".plt", "e") .EQ. ncurve, &
          "plot2: one data block per curve")
END BLOCK

! Test 3: plot(xv, ymat) with two line specifications
BLOCK
  CALL obj%plot(xv=x, ymat=ymat, lspec=String("w l;w p"))
  CALL OK(CountText(fname//".plt", '"-" w l') .EQ. 23, &
          "plot2: first lspec")
  CALL OK(CountText(fname//".plt", '"-" w p') .EQ. 22, &
          "plot2: second lspec")
END BLOCK

! Test 4: plot(xmat, ymat)
BLOCK
  CALL obj%plot(xmat=xmat, ymat=ymat)
  CALL OK(CountText(fname//".plt", '"-"') .EQ. ncurve, &
          "plot3: one command per curve")
END BLOCK

! Test 5: AddPlot
BLOCK
  DO jj = 1, ncurve
    CALL obj%AddPlot(x=x, y=ymat(:, jj), ls="w l", &
                     dataFileName=fname//"_data", append=jj .LT. ncurve)
  END DO
  CALL OK(CountText(fname//".plt", ".csv") .EQ. ncurve, &
          "AddPlot: one command per curve")
END BLOCK

CONTAINS

!> Number of lines of file filepath equal to text (trailing blanks and
! leading blanks are ignored)
FUNCTION CountLine(filepath, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  ans = 0
  CALL ReadAll(filepath, lines)
  DO ii = 1, SIZE(lines)
    isok = TRIM(ADJUSTL(lines(ii)%chars())) .EQ. TRIM(ADJUSTL(text))
    IF (isok) ans = ans + 1
  END DO
END FUNCTION CountLine

!> Number of lines of file filepath that contain text
FUNCTION CountText(filepath, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  ans = 0
  CALL ReadAll(filepath, lines)
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), text) .GT. 0) ans = ans + 1
  END DO
END FUNCTION CountText

!> Lines of the text file filepath
SUBROUTINE ReadAll(filepath, lines)
  CHARACTER(*), INTENT(IN) :: filepath
  TYPE(String), ALLOCATABLE, INTENT(OUT) :: lines(:)
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=filepath, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE()
  IF (.NOT. ALLOCATED(lines)) ALLOCATE (lines(0))
END SUBROUTINE ReadAll

END PROGRAM main
