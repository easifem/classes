!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the y axis
!
! The tests check that SetYScale sets the scale of the y axis and
! leaves the y2 axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: autoscale on the y axis only
BLOCK
  CALL obj%SetYScale("auto")
  CALL OK(obj%yaxis%tick%isConfigured, "SetYScale: isConfigured")
  CALL OK(obj%yaxis%tick%plotscale .EQ. 1, "SetYScale: plotscale")
  CALL OK(.NOT. obj%y2axis%tick%isConfigured, &
          "SetYScale: y2 tick untouched")
END BLOCK

END PROGRAM main
