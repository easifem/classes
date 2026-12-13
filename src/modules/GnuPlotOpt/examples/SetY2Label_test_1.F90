!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the secondary y-axis (y2) label
!
! The tests check that:
!
! - SetY2Label stores the settings of the y2-axis label,
! - the y-axis label is not changed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: settings of the y2 label
BLOCK
  CALL obj%SetY2Label("energy (J)", color="orange", fontSize=9, &
                      fontName="Arial", rotate=-90)
  CALL OK(obj%y2axis%label%isConfigured, "SetY2Label: isConfigured")
  CALL OK(obj%y2axis%label%text .EQ. "energy (J)", "SetY2Label: text")
  CALL OK(obj%y2axis%label%color .EQ. "orange", "SetY2Label: color")
  CALL OK(obj%y2axis%label%fontname .EQ. "Arial", &
          "SetY2Label: fontname")
  CALL OK(obj%y2axis%label%fontsize .EQ. 9, "SetY2Label: fontsize")
  CALL OK(obj%y2axis%label%rotate .EQ. -90, "SetY2Label: rotate")
END BLOCK

! Test 2: the y label is not changed
BLOCK
  CALL OK(.NOT. obj%yaxis%label%isConfigured, &
          "SetY2Label: y label untouched")
END BLOCK

END PROGRAM main
