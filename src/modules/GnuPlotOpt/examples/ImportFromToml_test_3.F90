!> author: Shion Shimizu
! date: 2026-12-17
! summary: Import an axis tick without limits from a toml file
!
! The tests read `GnuPlotOpt_data_3.toml` and check that:
!
! - a `tick` table without `lims` gives `hasLims = .FALSE.`,
! - a `tick` table with `lims` gives `hasLims = .TRUE.`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="plot", &
                        filename="GnuPlotOpt_data_3.toml")

! Test 1: x has a scale but no limits
BLOCK
  CALL OK(obj%xaxis%tick%isConfigured, "x: isConfigured")
  CALL OK(obj%xaxis%tick%plotscale .EQ. 2, "x: log scale")
  CALL OK(.NOT. obj%xaxis%tick%hasLims, "x: no limits")
END BLOCK

! Test 2: y has limits
BLOCK
  CALL OK(obj%yaxis%tick%hasLims, "y: has limits")
END BLOCK

END PROGRAM main
