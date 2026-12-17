!> author: Shion Shimizu
! date: 2026-12-17
! summary: Import the splot options twice into the same object
!
! The tests import tables of `GnuPlotOpt_data_4.toml` one after another
! into the same object and check that:
!
! - the new contour levels replace the old ones,
! - a `splotOpts` table without `levels` removes the old levels.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: three levels, then two levels
BLOCK
  CALL obj%ImportFromToml(tomlName="three", &
                          filename="GnuPlotOpt_data_4.toml")
  CALL OK(SIZE(obj%splotOpts%levels) .EQ. 3, "first import: size")

  CALL obj%ImportFromToml(tomlName="two", &
                          filename="GnuPlotOpt_data_4.toml")
  CALL OK(obj%splotOpts%discreteLevel, "second import: discreteLevel")
  CALL OK(SIZE(obj%splotOpts%levels) .EQ. 2, "second import: size")
END BLOCK

! Test 2: no levels
BLOCK
  CALL obj%ImportFromToml(tomlName="none", &
                          filename="GnuPlotOpt_data_4.toml")
  CALL OK(.NOT. obj%splotOpts%discreteLevel, "no levels: discreteLevel")
  CALL OK(.NOT. ALLOCATED(obj%splotOpts%levels), "no levels: removed")
END BLOCK

END PROGRAM main
