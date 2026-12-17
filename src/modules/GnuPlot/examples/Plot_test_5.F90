!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing plot2 and plot3 of GnuPlot_ without lspec
!
! The tests check the plot command for one curve and for three curves.
! Only the lines before the last one may end with a continuation.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plot5"
TYPE(GnuPlot_) :: obj
REAL(DFP) :: xmat(3, 3), ymat(3, 3)

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

xmat = SPREAD([0.0_DFP, 1.0_DFP, 2.0_DFP], dim=2, ncopies=3)
ymat = 2.0_DFP * xmat

! Test 1: one curve
BLOCK
  CALL obj%plot(xv=xmat(:, 1), ymat=ymat(:, 1:1))
  CALL OK(CountLine(fname//".plt", 'plot "-" notitle') .EQ. 1, &
          "plot2, one curve")
  CALL obj%plot(xmat=xmat(:, 1:1), ymat=ymat(:, 1:1))
  CALL OK(CountLine(fname//".plt", 'plot "-" notitle') .EQ. 1, &
          "plot3, one curve")
END BLOCK

! Test 2: three curves
BLOCK
  CALL obj%plot(xv=xmat(:, 1), ymat=ymat)
  CALL CheckThree("plot2")
  CALL obj%plot(xmat=xmat, ymat=ymat)
  CALL CheckThree("plot3")
END BLOCK

CONTAINS

!> Checks the three lines of the plot command
SUBROUTINE CheckThree(name)
  CHARACTER(*), INTENT(IN) :: name

  CALL OK(CountLine(fname//".plt", 'plot "-" notitle \') .EQ. 1, &
          name//", three curves: first command")
  CALL OK(CountLine(fname//".plt", ', "-" notitle \') .EQ. 1, &
          name//", three curves: second command")
  CALL OK(CountLine(fname//".plt", ', "-" notitle') .EQ. 1, &
          name//", three curves: last command")
END SUBROUTINE CheckThree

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
