!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the y-axis label
!
! The tests check that:
!
! - SetYLabel stores the settings of the y-axis label,
! - the y2-axis label is not changed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: settings of the y label
BLOCK
  CALL obj%SetYLabel("u (mm)", color="green", fontSize=11, &
                     fontName="Helvetica", rotate=90)
  CALL OK(obj%yaxis%label%isConfigured, "SetYLabel: isConfigured")
  CALL OK(obj%yaxis%label%text .EQ. "u (mm)", "SetYLabel: text")
  CALL OK(obj%yaxis%label%color .EQ. "green", "SetYLabel: color")
  CALL OK(obj%yaxis%label%fontname .EQ. "Helvetica", &
          "SetYLabel: fontname")
  CALL OK(obj%yaxis%label%fontsize .EQ. 11, "SetYLabel: fontsize")
  CALL OK(obj%yaxis%label%rotate .EQ. 90, "SetYLabel: rotate")
END BLOCK

! Test 2: the y2 label is not changed
BLOCK
  CALL OK(.NOT. obj%y2axis%label%isConfigured, &
          "SetYLabel: y2 label untouched")
END BLOCK

END PROGRAM main
