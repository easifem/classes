!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the secondary x axis (x2)
!
! The tests check that SetX2Scale sets the scale of the x2 axis and
! leaves the x axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: log scale on the x2 axis only
BLOCK
  CALL obj%SetX2Scale("log", logBase=3)
  CALL OK(obj%x2axis%tick%isConfigured, "SetX2Scale: isConfigured")
  CALL OK(obj%x2axis%tick%plotscale .EQ. 2, "SetX2Scale: plotscale")
  CALL OK(obj%x2axis%tick%logBase .EQ. 3, "SetX2Scale: logBase")
  CALL OK(.NOT. obj%xaxis%tick%isConfigured, &
          "SetX2Scale: x tick untouched")
END BLOCK

END PROGRAM main
