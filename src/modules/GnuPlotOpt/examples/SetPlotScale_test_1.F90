!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set an axis scale by the direction name
!
! The tests check that:
!
! - SetPlotScale sets the scale of the axis named by `direction`
!   ("x", "x2", "y", "y2", "z"),
! - the direction name is case-insensitive,
! - `logBase` is passed on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: each direction sets its own scale
BLOCK
  CALL obj%SetPlotScale("log", direction="x")
  CALL obj%SetPlotScale("auto", direction="x2")
  CALL obj%SetPlotScale("log", direction="y")
  CALL obj%SetPlotScale("auto", direction="y2")
  CALL obj%SetPlotScale("log", direction="z")
  CALL OK(obj%xaxis%tick%plotscale .EQ. 2, "x: log")
  CALL OK(obj%x2axis%tick%plotscale .EQ. 1, "x2: auto")
  CALL OK(obj%yaxis%tick%plotscale .EQ. 2, "y: log")
  CALL OK(obj%y2axis%tick%plotscale .EQ. 1, "y2: auto")
  CALL OK(obj%zaxis%tick%plotscale .EQ. 2, "z: log")
END BLOCK

! Test 2: upper-case direction and logBase
BLOCK
  CALL obj%SetPlotScale("log", direction="Y", logBase=2)
  CALL OK(obj%yaxis%tick%logBase .EQ. 2, "upper case Y: logBase")
END BLOCK

END PROGRAM main
