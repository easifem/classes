!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the colorbar
!
! The tests check that SetCBScale sets the colorbar scale and leaves
! the z axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: autoscale on the colorbar only
BLOCK
  CALL obj%SetCBScale("A")
  CALL OK(obj%cbAxis%tick%isConfigured, "SetCBScale: isConfigured")
  CALL OK(obj%cbAxis%tick%plotscale .EQ. 1, "SetCBScale: plotscale")
  CALL OK(.NOT. obj%zaxis%tick%isConfigured, &
          "SetCBScale: z tick untouched")
END BLOCK

END PROGRAM main
