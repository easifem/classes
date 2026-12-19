!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing the axis range that WritePlotSetup of GnuPlot_ writes
!
! A scale without limits must not write a range, because the limits are
! undefined. The tests check that:
!
! - a log scale alone writes no range, on any axis,
! - a log scale with limits writes both,
! - a tick table without limits, as from toml, writes no range.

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

CHARACTER(*), PARAMETER :: fname = "gp_writeplotsetup2"
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: log scale without limits on all axes
BLOCK
  CALL obj%SetXScale("log")
  CALL obj%SetX2Scale("log")
  CALL obj%SetYScale("log")
  CALL obj%SetY2Scale("log")
  CALL obj%SetZScale("log")
  CALL obj%SetCBScale("log")
  CALL obj%Initiate()
  CALL obj%WritePlotSetup()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set logscale") .EQ. 6, &
          "log scale: six axes")
  CALL OK(CountText(fname//".plt", "range [") .EQ. 0, &
          "log scale: no range")
END BLOCK

! Test 2: limits for x only
BLOCK
  CALL obj%SetXLim([1.0_DFP, 100.0_DFP])
  CALL obj%Initiate()
  CALL obj%WritePlotSetup()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set logscale x 10") .EQ. 1, &
          "x limits: log scale")
  CALL OK(CountText(fname//".plt", "set xrange [") .EQ. 1, &
          "x limits: x range")
  CALL OK(CountText(fname//".plt", "range [") .EQ. 1, &
          "x limits: no other range")
END BLOCK

! Test 3: a configured tick without scale and limits
BLOCK
  TYPE(GnuPlot_) :: obj2

  CALL obj2%SetFilename(fname)
  CALL obj2%SetCommandLine("")
  obj2%opts%yaxis%tick%isConfigured = .TRUE.
  CALL obj2%Initiate()
  CALL obj2%WritePlotSetup()
  CALL obj2%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "range [") .EQ. 0, &
          "tick without limits: no range")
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
