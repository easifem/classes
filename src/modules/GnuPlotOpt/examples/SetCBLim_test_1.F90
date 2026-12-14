!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the colorbar limits
!
! The tests check that SetCBLim stores the colorbar limits, marks the
! colorbar tick as configured and leaves the z axis unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: limits are stored on the colorbar only
BLOCK
  CALL obj%SetCBLim([-1.0_DFP, 1.0_DFP])
  CALL OK(obj%cbAxis%tick%isConfigured, "SetCBLim: isConfigured")
  CALL OK(ALL(obj%cbAxis%tick%lims .EQ. [-1.0_DFP, 1.0_DFP]), &
          "SetCBLim: lims")
  CALL OK(.NOT. obj%zaxis%tick%isConfigured, &
          "SetCBLim: z tick untouched")
END BLOCK

END PROGRAM main
