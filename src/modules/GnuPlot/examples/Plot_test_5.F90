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
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plot5"
TYPE(GnuPlot_) :: obj
REAL(DFP) :: xmat(3, 3), ymat(3, 3)

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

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
