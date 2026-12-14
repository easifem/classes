!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the colorbar label
!
! The tests check that:
!
! - SetCBLabel stores the settings of the colorbar label,
! - the z-axis label is not changed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: settings of the colorbar label
BLOCK
  CALL obj%SetCBLabel("temperature", color="purple", fontSize=8, &
                      fontName="Arial", rotate=270)
  CALL OK(obj%cbAxis%label%isConfigured, "SetCBLabel: isConfigured")
  CALL OK(obj%cbAxis%label%text .EQ. "temperature", "SetCBLabel: text")
  CALL OK(obj%cbAxis%label%color .EQ. "purple", "SetCBLabel: color")
  CALL OK(obj%cbAxis%label%fontname .EQ. "Arial", &
          "SetCBLabel: fontname")
  CALL OK(obj%cbAxis%label%fontsize .EQ. 8, "SetCBLabel: fontsize")
  CALL OK(obj%cbAxis%label%rotate .EQ. 270, "SetCBLabel: rotate")
END BLOCK

! Test 2: the z label is not changed
BLOCK
  CALL OK(.NOT. obj%zaxis%label%isConfigured, &
          "SetCBLabel: z label untouched")
END BLOCK

END PROGRAM main
