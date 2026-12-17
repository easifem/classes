!> author: Shion Shimizu
! date: 2026-12-17
! summary: A scale alone does not give the axis limits
!
! The tests check that `hasLims` of the tick:
!
! - stays false when only a scale setter runs,
! - becomes true when a limit setter runs, and a scale setter keeps it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a scale without limits
BLOCK
  CALL obj%SetXScale("log")
  CALL obj%SetX2Scale("log")
  CALL obj%SetYScale("log")
  CALL obj%SetY2Scale("log")
  CALL obj%SetZScale("log")
  CALL obj%SetCBScale("log")
  CALL OK(obj%xaxis%tick%isConfigured, "log: x isConfigured")
  CALL OK(.NOT. obj%xaxis%tick%hasLims, "log: x has no limits")
  CALL OK(.NOT. obj%x2axis%tick%hasLims, "log: x2 has no limits")
  CALL OK(.NOT. obj%yaxis%tick%hasLims, "log: y has no limits")
  CALL OK(.NOT. obj%y2axis%tick%hasLims, "log: y2 has no limits")
  CALL OK(.NOT. obj%zaxis%tick%hasLims, "log: z has no limits")
  CALL OK(.NOT. obj%cbAxis%tick%hasLims, "log: cb has no limits")
END BLOCK

! Test 2: the limit setters set the flag
BLOCK
  REAL(DFP), PARAMETER :: lims(2) = [1.0_DFP, 10.0_DFP]

  CALL obj%SetXLim(lims)
  CALL obj%SetX2Lim(lims)
  CALL obj%SetYLim(lims)
  CALL obj%SetY2Lim(lims)
  CALL obj%SetZLim(lims)
  CALL obj%SetCBLim(lims)
  CALL OK(obj%xaxis%tick%hasLims, "limits: x")
  CALL OK(obj%x2axis%tick%hasLims, "limits: x2")
  CALL OK(obj%yaxis%tick%hasLims, "limits: y")
  CALL OK(obj%y2axis%tick%hasLims, "limits: y2")
  CALL OK(obj%zaxis%tick%hasLims, "limits: z")
  CALL OK(obj%cbAxis%tick%hasLims, "limits: cb")
END BLOCK

! Test 3: a scale setter keeps the limits
BLOCK
  CALL obj%SetXScale("log", logBase=2)
  CALL OK(obj%xaxis%tick%hasLims, "log after limits: x keeps them")
END BLOCK

END PROGRAM main
