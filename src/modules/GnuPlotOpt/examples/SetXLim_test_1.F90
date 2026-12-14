!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the x-axis limits
!
! The tests check that:
!
! - SetXLim stores the limits and marks the x tick as configured,
! - a second call replaces the limits.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: limits are stored
BLOCK
  CALL obj%SetXLim([0.0_DFP, 2.0_DFP])
  CALL OK(obj%xaxis%tick%isConfigured, "SetXLim: isConfigured")
  CALL OK(ALL(obj%xaxis%tick%lims .EQ. [0.0_DFP, 2.0_DFP]), &
          "SetXLim: lims")
  CALL OK(.NOT. obj%x2axis%tick%isConfigured, &
          "SetXLim: x2 tick untouched")
END BLOCK

! Test 2: a second call replaces the limits
BLOCK
  CALL obj%SetXLim([-1.0_DFP, 1.0_DFP])
  CALL OK(ALL(obj%xaxis%tick%lims .EQ. [-1.0_DFP, 1.0_DFP]), &
          "SetXLim: lims replaced")
END BLOCK

END PROGRAM main
