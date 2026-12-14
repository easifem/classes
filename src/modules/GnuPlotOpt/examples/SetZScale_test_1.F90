!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the z axis
!
! The tests check that SetZScale sets the scale of the z axis and
! leaves the colorbar unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: log scale on the z axis only
BLOCK
  CALL obj%SetZScale("log", logBase=2)
  CALL OK(obj%zaxis%tick%isConfigured, "SetZScale: isConfigured")
  CALL OK(obj%zaxis%tick%plotscale .EQ. 2, "SetZScale: plotscale")
  CALL OK(obj%zaxis%tick%logBase .EQ. 2, "SetZScale: logBase")
  CALL OK(.NOT. obj%cbAxis%tick%isConfigured, &
          "SetZScale: cb tick untouched")
END BLOCK

END PROGRAM main
