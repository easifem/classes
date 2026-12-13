!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the secondary x-axis (x2) limits
!
! The tests check that SetX2Lim stores the limits of the x2 axis,
! marks its tick as configured and leaves the x axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: limits are stored on the x2 axis only
BLOCK
  CALL obj%SetX2Lim([10.0_DFP, 20.0_DFP])
  CALL OK(obj%x2axis%tick%isConfigured, "SetX2Lim: isConfigured")
  CALL OK(ALL(obj%x2axis%tick%lims .EQ. [10.0_DFP, 20.0_DFP]), &
          "SetX2Lim: lims")
  CALL OK(.NOT. obj%xaxis%tick%isConfigured, &
          "SetX2Lim: x tick untouched")
END BLOCK

END PROGRAM main
