!> author: Shion Shimizu
! date: 2026-12-17
! summary: Set the colorbar axis by the direction name
!
! The tests check that SetAxisLim, SetPlotScale and SetAxisLabel accept
! the direction "cb" in any case, and that an unknown direction changes
! nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: an unknown direction
BLOCK
  CALL obj%SetAxisLim([0.0_DFP, 1.0_DFP], direction="c")
  CALL obj%SetPlotScale("log", direction="c")
  CALL obj%SetAxisLabel(direction="c", label="value")
  CALL OK(.NOT. obj%cbAxis%tick%isConfigured, "unknown: no tick")
  CALL OK(.NOT. obj%cbAxis%label%isConfigured, "unknown: no label")
END BLOCK

! Test 2: the colorbar
BLOCK
  CALL obj%SetAxisLim([0.0_DFP, 1.0_DFP], direction="cb")
  CALL OK(obj%cbAxis%tick%isConfigured, "SetAxisLim: cb configured")
  IF (obj%cbAxis%tick%isConfigured) THEN
    CALL OK(ALL(obj%cbAxis%tick%lims .EQ. [0.0_DFP, 1.0_DFP]), &
            "SetAxisLim: cb limits")
  END IF
  CALL obj%SetPlotScale("log", direction="CB", logBase=2)
  CALL OK(obj%cbAxis%tick%plotscale .EQ. 2, "SetPlotScale: cb scale")
  CALL OK(obj%cbAxis%tick%logBase .EQ. 2, "SetPlotScale: cb logBase")
  CALL obj%SetAxisLabel(direction="Cb", label="value", color="red")
  CALL OK(obj%cbAxis%label%isConfigured, "SetAxisLabel: cb configured")
  IF (obj%cbAxis%label%isConfigured) THEN
    CALL OK(obj%cbAxis%label%text .EQ. "value", "SetAxisLabel: cb text")
  END IF
END BLOCK

END PROGRAM main
