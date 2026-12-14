!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the secondary y-axis (y2) limits
!
! The tests check that SetY2Lim stores the limits of the y2 axis,
! marks its tick as configured and leaves the y axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: limits are stored on the y2 axis only
BLOCK
  CALL obj%SetY2Lim([0.0_DFP, 100.0_DFP])
  CALL OK(obj%y2axis%tick%isConfigured, "SetY2Lim: isConfigured")
  CALL OK(ALL(obj%y2axis%tick%lims .EQ. [0.0_DFP, 100.0_DFP]), &
          "SetY2Lim: lims")
  CALL OK(.NOT. obj%yaxis%tick%isConfigured, &
          "SetY2Lim: y tick untouched")
END BLOCK

END PROGRAM main
