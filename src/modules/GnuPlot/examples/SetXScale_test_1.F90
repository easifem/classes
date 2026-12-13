!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetXScale, SetX2Scale, SetYScale, SetY2Scale,
! SetZScale, SetCBScale and SetPlotScale of GnuPlot_
!
! scaleChar "log" (or "l") selects a log scale with base logBase
! (default 10); "auto" (or "a") selects autoscale. WritePlotSetup then
! writes `set logscale <axis> <base>` or `set autoscale <axis>`.
! A log scale axis also writes its range, so set its limits too.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_setxscale"
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: log scale with a given base
BLOCK
  CALL obj%SetXLim([1.0_DFP, 100.0_DFP])
  CALL obj%SetXScale("log", logBase=2)
  CALL OK(obj%opts%xaxis%tick%plotscale .EQ. 2, "SetXScale: log")
  CALL OK(obj%opts%xaxis%tick%logBase .EQ. 2, "SetXScale: logBase")
END BLOCK

! Test 2: log scale with the default base 10
BLOCK
  CALL obj%SetX2Lim([1.0_DFP, 100.0_DFP])
  CALL obj%SetX2Scale("L")
  CALL OK(obj%opts%x2axis%tick%plotscale .EQ. 2, "SetX2Scale: log")
  CALL OK(obj%opts%x2axis%tick%logBase .EQ. 10, &
          "SetX2Scale: default logBase")
END BLOCK

! Test 3: autoscale
BLOCK
  CALL obj%SetYScale("auto")
  CALL OK(obj%opts%yaxis%tick%isConfigured .AND. &
          obj%opts%yaxis%tick%plotscale .EQ. 1, "SetYScale: auto")
  CALL obj%SetY2Scale("a")
  CALL OK(obj%opts%y2axis%tick%plotscale .EQ. 1, "SetY2Scale: auto")
END BLOCK

! Test 4: SetZScale, SetCBScale and SetPlotScale
BLOCK
  CALL obj%SetZLim([1.0_DFP, 10.0_DFP])
  CALL obj%SetZScale("log")
  CALL OK(obj%opts%zaxis%tick%plotscale .EQ. 2, "SetZScale: log")

  CALL obj%SetCBLim([1.0_DFP, 10.0_DFP])
  CALL obj%SetCBScale("log", logBase=10)
  CALL OK(obj%opts%cbAxis%tick%plotscale .EQ. 2, "SetCBScale: log")

  ! SetPlotScale selects the axis by name
  CALL obj%SetPlotScale("auto", direction="y")
  CALL OK(obj%opts%yaxis%tick%plotscale .EQ. 1, "SetPlotScale: y")
  CALL obj%SetPlotScale("log", direction="Z", logBase=3)
  CALL OK(obj%opts%zaxis%tick%logBase .EQ. 3, "SetPlotScale: z logBase")
END BLOCK

! Test 5: an unknown scale name selects the linear scale
BLOCK
  CALL obj%SetY2Scale("linear")
  CALL OK(obj%opts%y2axis%tick%plotscale .EQ. 0, "SetY2Scale: linear")
  CALL obj%SetY2Scale("auto")
END BLOCK

! Test 6: lines written by WritePlotSetup
BLOCK
  CALL obj%Initiate()
  CALL obj%WritePlotSetup()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set logscale x 2") .EQ. 1, &
          "logscale x 2")
  CALL OK(CountText(fname//".plt", "set logscale x2 10") .EQ. 1, &
          "logscale x2 10")
  CALL OK(CountText(fname//".plt", "set autoscale y") .EQ. 2, &
          "autoscale y and y2")
  CALL OK(CountText(fname//".plt", "set logscale z 3") .EQ. 1, &
          "logscale z 3")
  CALL OK(CountText(fname//".plt", "set logscale cb 10") .EQ. 1, &
          "logscale cb 10")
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

END PROGRAM main
