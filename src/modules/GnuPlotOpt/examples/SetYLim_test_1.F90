!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the y-axis limits
!
! The tests check that SetYLim stores the limits of the y axis,
! marks its tick as configured and leaves the y2 axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: limits are stored on the y axis only
BLOCK
  CALL obj%SetYLim([-5.0_DFP, 5.0_DFP])
  CALL OK(obj%yaxis%tick%isConfigured, "SetYLim: isConfigured")
  CALL OK(ALL(obj%yaxis%tick%lims .EQ. [-5.0_DFP, 5.0_DFP]), &
          "SetYLim: lims")
  CALL OK(.NOT. obj%y2axis%tick%isConfigured, &
          "SetYLim: y2 tick untouched")
END BLOCK

END PROGRAM main
