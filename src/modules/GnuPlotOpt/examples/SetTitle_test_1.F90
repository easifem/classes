!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the plot title
!
! The tests check that:
!
! - SetTitle stores the text, color, font, size and rotation,
! - a blank title changes nothing,
! - a second call keeps the settings it does not give.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: all settings given
BLOCK
  CALL obj%SetTitle("Displacement", color="blue", fontSize=16, &
                    fontName="Arial", rotate=0)
  CALL OK(obj%title%isConfigured, "SetTitle: isConfigured")
  CALL OK(obj%title%text .EQ. "Displacement", "SetTitle: text")
  CALL OK(obj%title%color .EQ. "blue", "SetTitle: color")
  CALL OK(obj%title%fontname .EQ. "Arial", "SetTitle: fontname")
  CALL OK(obj%title%fontsize .EQ. 16, "SetTitle: fontsize")
  CALL OK(obj%title%rotate .EQ. 0, "SetTitle: rotate")
END BLOCK

! Test 2: a blank title changes nothing
BLOCK
  CALL obj%SetTitle("   ", color="red")
  CALL OK(obj%title%text .EQ. "Displacement", "blank: text kept")
  CALL OK(obj%title%color .EQ. "blue", "blank: color kept")
END BLOCK

! Test 3: a second call keeps the other settings
BLOCK
  CALL obj%SetTitle("Stress")
  CALL OK(obj%title%text .EQ. "Stress", "second: text")
  CALL OK(obj%title%fontname .EQ. "Arial", "second: fontname kept")
  CALL OK(obj%title%fontsize .EQ. 16, "second: fontsize kept")
END BLOCK

END PROGRAM main
