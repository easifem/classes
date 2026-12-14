!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetXLim, SetX2Lim, SetYLim, SetY2Lim, SetZLim,
! SetCBLim and SetAxisLim of GnuPlot_
!
! Each method stores the axis range [min, max] in the tick of the axis
! and marks the tick as configured. WritePlotSetup then writes
! `set <axis>range [min:max]`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE GnuPlotOpt_Class, ONLY: GnuPlotTick_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_setxlim"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: one setter for each axis
BLOCK
  CALL obj%SetXLim([0.0_DFP, 1.0_DFP])
  CALL obj%SetX2Lim([0.0_DFP, 2.0_DFP])
  CALL obj%SetYLim([-1.0_DFP, 1.0_DFP])
  CALL obj%SetY2Lim([-2.0_DFP, 2.0_DFP])
  CALL obj%SetZLim([0.0_DFP, 3.0_DFP])
  CALL obj%SetCBLim([0.0_DFP, 4.0_DFP])

  CALL OK(IsSet(obj%opts%xaxis%tick, [0.0_DFP, 1.0_DFP]), "SetXLim")
  CALL OK(IsSet(obj%opts%x2axis%tick, [0.0_DFP, 2.0_DFP]), "SetX2Lim")
  CALL OK(IsSet(obj%opts%yaxis%tick, [-1.0_DFP, 1.0_DFP]), "SetYLim")
  CALL OK(IsSet(obj%opts%y2axis%tick, [-2.0_DFP, 2.0_DFP]), "SetY2Lim")
  CALL OK(IsSet(obj%opts%zaxis%tick, [0.0_DFP, 3.0_DFP]), "SetZLim")
  CALL OK(IsSet(obj%opts%cbAxis%tick, [0.0_DFP, 4.0_DFP]), "SetCBLim")
END BLOCK

! Test 2: SetAxisLim selects the axis by name (case does not matter)
BLOCK
  CALL obj%SetAxisLim([5.0_DFP, 6.0_DFP], direction="x")
  CALL OK(IsSet(obj%opts%xaxis%tick, [5.0_DFP, 6.0_DFP]), &
          "SetAxisLim: x")
  CALL obj%SetAxisLim([7.0_DFP, 8.0_DFP], direction="Y2")
  CALL OK(IsSet(obj%opts%y2axis%tick, [7.0_DFP, 8.0_DFP]), &
          "SetAxisLim: y2")
END BLOCK

! Test 3: WritePlotSetup writes one range line for each axis
BLOCK
  CALL obj%Initiate()
  CALL obj%WritePlotSetup()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set xrange [") .EQ. 1, "xrange")
  CALL OK(CountText(fname//".plt", "set x2range [") .EQ. 1, "x2range")
  CALL OK(CountText(fname//".plt", "set yrange [") .EQ. 1, "yrange")
  CALL OK(CountText(fname//".plt", "set y2range [") .EQ. 1, "y2range")
  CALL OK(CountText(fname//".plt", "set zrange [") .EQ. 1, "zrange")
  CALL OK(CountText(fname//".plt", "set cbrange [") .EQ. 1, "cbrange")
END BLOCK

CONTAINS

!> True if the tick is configured and its limits equal lims
FUNCTION IsSet(tick, lims) RESULT(ans)
  TYPE(GnuPlotTick_), INTENT(IN) :: tick
  REAL(DFP), INTENT(IN) :: lims(2)
  LOGICAL(LGT) :: ans
  ans = tick%isConfigured .AND. ALL(ABS(tick%lims - lims) .LT. tol)
END FUNCTION IsSet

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

END PROGRAM main
