!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the z-axis limits
!
! The tests check that SetZLim stores the limits of the z axis,
! marks its tick as configured and leaves the colorbar unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: limits are stored on the z axis only
BLOCK
  CALL obj%SetZLim([0.5_DFP, 1.5_DFP])
  CALL OK(obj%zaxis%tick%isConfigured, "SetZLim: isConfigured")
  CALL OK(ALL(obj%zaxis%tick%lims .EQ. [0.5_DFP, 1.5_DFP]), &
          "SetZLim: lims")
  CALL OK(.NOT. obj%cbAxis%tick%isConfigured, &
          "SetZLim: cb tick untouched")
END BLOCK

END PROGRAM main
