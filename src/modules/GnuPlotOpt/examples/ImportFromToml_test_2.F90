!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import gnuplot options from a toml table
!
! The tests read a toml file into a table, take its `[plot]` node and
! pass it to `ImportFromToml(table)`. They check that:
!
! - the values of the node are read,
! - a node with only `filename` keeps the default values of the
!   other settings.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: read the values of a full node
BLOCK
  TYPE(GnuPlotOpt_) :: obj
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node

  CALL GetValue(table=table, filename="GnuPlotOpt_data_1.toml")
  node => NULL()
  CALL toml_get(table, "plot", node)
  CALL obj%ImportFromToml(table=node)

  CALL OK(obj%filename%chars() .EQ. "my_plot", "full: filename")
  CALL OK(obj%termType%chars() .EQ. "pngcairo", "full: termType")
  CALL OK(obj%xaxis%label%text .EQ. "time", "full: xlabel")
  node => NULL()
END BLOCK

! Test 2: a node with only filename keeps the defaults
BLOCK
  TYPE(GnuPlotOpt_) :: obj
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node

  CALL GetValue(table=table, filename="GnuPlotOpt_data_2.toml")
  node => NULL()
  CALL toml_get(table, "plot", node)
  CALL obj%ImportFromToml(table=node)

  CALL OK(obj%filename%chars() .EQ. "short", "short: filename")
  CALL OK(obj%commandline%chars() .EQ. "gnuplot --persist", &
          "short: default commandline")
  CALL OK(obj%useDefaultTerm, "short: default terminal")
  CALL OK(obj%useDefaultPreset, "short: useDefaultPreset")
  CALL OK(obj%runAfterWrite, "short: runAfterWrite")
  CALL OK(.NOT. obj%pauseAfterDraw, "short: pauseAfterDraw")
  CALL OK(.NOT. obj%xaxis%label%isConfigured, &
          "short: xlabel not configured")
  CALL OK(.NOT. obj%splotOpts%discreteLevel, &
          "short: no discrete levels")
  node => NULL()
END BLOCK

END PROGRAM main
