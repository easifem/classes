!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set axis limits by the direction name
!
! The tests check that:
!
! - SetAxisLim sets the limits of the axis named by `direction`
!   ("x", "x2", "y", "y2", "z"),
! - the direction name is case-insensitive.
!
! The tests always pass `direction`: see the docblock of SetAxisLim.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: each direction sets its own limits
BLOCK
  CALL obj%SetAxisLim([1.0_DFP, 2.0_DFP], direction="x")
  CALL obj%SetAxisLim([3.0_DFP, 4.0_DFP], direction="x2")
  CALL obj%SetAxisLim([5.0_DFP, 6.0_DFP], direction="y")
  CALL obj%SetAxisLim([7.0_DFP, 8.0_DFP], direction="y2")
  CALL obj%SetAxisLim([9.0_DFP, 10.0_DFP], direction="z")
  CALL OK(ALL(obj%xaxis%tick%lims .EQ. [1.0_DFP, 2.0_DFP]), "x")
  CALL OK(ALL(obj%x2axis%tick%lims .EQ. [3.0_DFP, 4.0_DFP]), "x2")
  CALL OK(ALL(obj%yaxis%tick%lims .EQ. [5.0_DFP, 6.0_DFP]), "y")
  CALL OK(ALL(obj%y2axis%tick%lims .EQ. [7.0_DFP, 8.0_DFP]), "y2")
  CALL OK(ALL(obj%zaxis%tick%lims .EQ. [9.0_DFP, 10.0_DFP]), "z")
  CALL OK(obj%zaxis%tick%isConfigured, "z: isConfigured")
END BLOCK

! Test 2: upper-case direction
BLOCK
  CALL obj%SetAxisLim([-1.0_DFP, 0.0_DFP], direction="X2")
  CALL OK(ALL(obj%x2axis%tick%lims .EQ. [-1.0_DFP, 0.0_DFP]), &
          "upper case X2")
END BLOCK

END PROGRAM main
