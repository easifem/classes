!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set an axis label by its direction name
!
! The tests check that:
!
! - SetAxisLabel sets the label of the axis named by `direction`
!   ("x", "x2", "y", "y2", "z"),
! - the direction name is case-insensitive,
! - the other settings are passed on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: each direction sets its own label
BLOCK
  CALL obj%SetAxisLabel(direction="x", label="lx")
  CALL obj%SetAxisLabel(direction="x2", label="lx2")
  CALL obj%SetAxisLabel(direction="y", label="ly")
  CALL obj%SetAxisLabel(direction="y2", label="ly2")
  CALL obj%SetAxisLabel(direction="z", label="lz")
  CALL OK(obj%xaxis%label%text .EQ. "lx", "direction x")
  CALL OK(obj%x2axis%label%text .EQ. "lx2", "direction x2")
  CALL OK(obj%yaxis%label%text .EQ. "ly", "direction y")
  CALL OK(obj%y2axis%label%text .EQ. "ly2", "direction y2")
  CALL OK(obj%zaxis%label%text .EQ. "lz", "direction z")
END BLOCK

! Test 2: upper-case direction and other settings
BLOCK
  CALL obj%SetAxisLabel(direction="Y", label="v", color="blue", &
                        fontSize=14, fontName="Arial", rotate=90)
  CALL OK(obj%yaxis%label%text .EQ. "v", "upper case: text")
  CALL OK(obj%yaxis%label%color .EQ. "blue", "upper case: color")
  CALL OK(obj%yaxis%label%fontname .EQ. "Arial", "upper case: fontname")
  CALL OK(obj%yaxis%label%fontsize .EQ. 14, "upper case: fontsize")
  CALL OK(obj%yaxis%label%rotate .EQ. 90, "upper case: rotate")
END BLOCK

END PROGRAM main
