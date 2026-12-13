!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the secondary x-axis (x2) label
!
! The tests check that:
!
! - SetX2Label stores the settings of the x2-axis label,
! - the x-axis label is not changed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: settings of the x2 label
BLOCK
  CALL obj%SetX2Label("frequency (Hz)", color="gray", fontSize=10, &
                      fontName="Courier", rotate=5)
  CALL OK(obj%x2axis%label%isConfigured, "SetX2Label: isConfigured")
  CALL OK(obj%x2axis%label%text .EQ. "frequency (Hz)", &
          "SetX2Label: text")
  CALL OK(obj%x2axis%label%color .EQ. "gray", "SetX2Label: color")
  CALL OK(obj%x2axis%label%fontname .EQ. "Courier", &
          "SetX2Label: fontname")
  CALL OK(obj%x2axis%label%fontsize .EQ. 10, "SetX2Label: fontsize")
  CALL OK(obj%x2axis%label%rotate .EQ. 5, "SetX2Label: rotate")
END BLOCK

! Test 2: the x label is not changed
BLOCK
  CALL OK(.NOT. obj%xaxis%label%isConfigured, &
          "SetX2Label: x label untouched")
END BLOCK

END PROGRAM main
