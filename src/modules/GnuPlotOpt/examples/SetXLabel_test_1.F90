!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the x-axis label
!
! The tests check that:
!
! - SetXLabel stores the text, color, font, size and rotation of the
!   x-axis label,
! - without a font name the font name is empty,
! - a blank label changes nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: all settings given
BLOCK
  TYPE(GnuPlotOpt_) :: obj
  CALL obj%SetXLabel("x (m)", color="black", fontSize=12, &
                     fontName="Arial", rotate=0)
  CALL OK(obj%xaxis%label%isConfigured, "SetXLabel: isConfigured")
  CALL OK(obj%xaxis%label%text .EQ. "x (m)", "SetXLabel: text")
  CALL OK(obj%xaxis%label%color .EQ. "black", "SetXLabel: color")
  CALL OK(obj%xaxis%label%fontname .EQ. "Arial", "SetXLabel: fontname")
  CALL OK(obj%xaxis%label%fontsize .EQ. 12, "SetXLabel: fontsize")
  CALL OK(obj%xaxis%label%rotate .EQ. 0, "SetXLabel: rotate")
  CALL OK(.NOT. obj%yaxis%label%isConfigured, &
          "SetXLabel: y label untouched")
END BLOCK

! Test 2: only the text
BLOCK
  TYPE(GnuPlotOpt_) :: obj
  CALL obj%SetXLabel("x")
  CALL OK(obj%xaxis%label%text .EQ. "x", "text only: text")
  CALL OK(LEN(obj%xaxis%label%fontname) .EQ. 0, &
          "text only: empty fontname")
END BLOCK

! Test 3: a blank label changes nothing
BLOCK
  TYPE(GnuPlotOpt_) :: obj
  CALL obj%SetXLabel("")
  CALL OK(.NOT. obj%xaxis%label%isConfigured, "blank: not configured")
END BLOCK

END PROGRAM main
