!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the z-axis label
!
! The tests check that:
!
! - SetZLabel stores the settings of the z-axis label,
! - the colorbar label is not changed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: settings of the z label
BLOCK
  CALL obj%SetZLabel("p (kPa)", color="red", fontSize=13, &
                     fontName="Times", rotate=0)
  CALL OK(obj%zaxis%label%isConfigured, "SetZLabel: isConfigured")
  CALL OK(obj%zaxis%label%text .EQ. "p (kPa)", "SetZLabel: text")
  CALL OK(obj%zaxis%label%color .EQ. "red", "SetZLabel: color")
  CALL OK(obj%zaxis%label%fontname .EQ. "Times", "SetZLabel: fontname")
  CALL OK(obj%zaxis%label%fontsize .EQ. 13, "SetZLabel: fontsize")
  CALL OK(obj%zaxis%label%rotate .EQ. 0, "SetZLabel: rotate")
END BLOCK

! Test 2: the colorbar label is not changed
BLOCK
  CALL OK(.NOT. obj%cbAxis%label%isConfigured, &
          "SetZLabel: cb label untouched")
END BLOCK

END PROGRAM main
