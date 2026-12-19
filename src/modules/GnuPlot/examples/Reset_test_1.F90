!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing Reset of GnuPlot_ before a new plot
!
! Reset must remove the settings of the old plot. The tests check that
! the script of a plot after Reset:
!
! - has no title, label, range or log scale of the old plot,
! - still has the plot command.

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

CHARACTER(*), PARAMETER :: fname = "gp_reset1"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 1.0_DFP, 4.0_DFP]

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

CALL obj%SetTitle("old title")
CALL obj%SetXLabel("old label")
CALL obj%SetXLim([1.0_DFP, 5.0_DFP])
CALL obj%SetYScale("log")

CALL obj%Reset()

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
CALL obj%plot(x1=x, y1=y, ls1="w l")

! Test 1: the old settings are gone
BLOCK
  CALL OK(CountText(fname//".plt", "old title") .EQ. 0, "no old title")
  CALL OK(CountText(fname//".plt", "old label") .EQ. 0, "no old label")
  CALL OK(CountText(fname//".plt", "range [") .EQ. 0, "no old range")
  CALL OK(CountText(fname//".plt", "logscale") .EQ. 0, &
          "no old log scale")
END BLOCK

! Test 2: the new plot
BLOCK
  CALL OK(CountText(fname//".plt", 'plot "-"') .EQ. 1, "plot command")
END BLOCK

CONTAINS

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
