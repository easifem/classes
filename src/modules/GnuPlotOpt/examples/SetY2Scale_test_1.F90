!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the secondary y axis (y2)
!
! The tests check that SetY2Scale sets the scale of the y2 axis and
! leaves the y axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: log scale on the y2 axis only
BLOCK
  CALL obj%SetY2Scale("LOG")
  CALL OK(obj%y2axis%tick%isConfigured, "SetY2Scale: isConfigured")
  CALL OK(obj%y2axis%tick%plotscale .EQ. 2, "SetY2Scale: plotscale")
  CALL OK(obj%y2axis%tick%logBase .EQ. 10, "SetY2Scale: logBase")
  CALL OK(.NOT. obj%yaxis%tick%isConfigured, &
          "SetY2Scale: y tick untouched")
END BLOCK

END PROGRAM main
