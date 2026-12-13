!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import gnuplot options from a toml file
!
! The tests read the `[plot]` table of `GnuPlotOpt_data_1.toml`
! with `ImportFromToml(tomlName, filename)` and check that:
!
! - file name, output and command line are read,
! - options and scripts are read as string vectors,
! - the logical flags are read,
! - the `[plot.term]` table sets the terminal,
! - the `[plot.x]` table sets the x-axis label and tick,
! - the `[plot.plotOpts]` and `[plot.splotOpts]` tables are read.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="plot", &
                        filename="GnuPlotOpt_data_1.toml")

! Test 1: file name, output and command line
BLOCK
  CALL OK(obj%filename%chars() .EQ. "my_plot", "filename")
  CALL OK(obj%output%chars() .EQ. "my_plot.png", "output")
  CALL OK(obj%commandline%chars() .EQ. "gnuplot", "commandline")
END BLOCK

! Test 2: options and scripts
BLOCK
  CALL OK(SIZE(obj%options) .EQ. 2, "options: size")
  CALL OK(obj%options(1)%chars() .EQ. "set grid", "options(1)")
  CALL OK(obj%options(2)%chars() .EQ. "set key left", "options(2)")
  CALL OK(SIZE(obj%scripts) .EQ. 1, "scripts: size")
  CALL OK(obj%scripts(1)%chars() .EQ. "plot sin(x)", "scripts(1)")
END BLOCK

! Test 3: logical flags
BLOCK
  CALL OK(.NOT. obj%useDefaultPreset, "useDefaultPreset")
  CALL OK(.NOT. obj%runAfterWrite, "runAfterWrite")
  CALL OK(obj%pauseAfterDraw, "pauseAfterDraw")
END BLOCK

! Test 4: terminal
BLOCK
  CALL OK(.NOT. obj%useDefaultTerm, "term: useDefaultTerm")
  CALL OK(obj%termType%chars() .EQ. "pngcairo", "term: termType")
  CALL OK(ALL(obj%termSize .EQ. [800, 600]), "term: termSize")
  CALL OK(obj%termFont%chars() .EQ. "Arial", "term: termFont")
  CALL OK(obj%termFontSize .EQ. 12, "term: termFontSize")
END BLOCK

! Test 5: x-axis label and tick
BLOCK
  CALL OK(obj%xaxis%label%isConfigured, "xlabel: isConfigured")
  CALL OK(obj%xaxis%label%text .EQ. "time", "xlabel: text")
  CALL OK(obj%xaxis%label%color .EQ. "red", "xlabel: color")
  CALL OK(obj%xaxis%label%fontname .EQ. "Arial", "xlabel: fontname")
  CALL OK(obj%xaxis%label%fontsize .EQ. 14, "xlabel: fontsize")
  CALL OK(obj%xaxis%label%rotate .EQ. 45, "xlabel: rotate")
  CALL OK(obj%xaxis%tick%isConfigured, "xtick: isConfigured")
  CALL OK(obj%xaxis%tick%plotscale .EQ. 2, "xtick: log scale")
  CALL OK(obj%xaxis%tick%logBase .EQ. 2, "xtick: logBase")
  CALL OK(ABS(obj%xaxis%tick%lims(1) - 1.0_DFP) .LT. tol .AND. &
          ABS(obj%xaxis%tick%lims(2) - 100.0_DFP) .LT. tol, &
          "xtick: lims")
  CALL OK(.NOT. obj%yaxis%label%isConfigured, &
          "ylabel: not configured")
END BLOCK

! Test 6: plot options
BLOCK
  CALL OK(obj%plotOpts%dataStyle%chars() .EQ. "lines", &
          "plotOpts: dataStyle")
  CALL OK(obj%plotOpts%scaleData, "plotOpts: scaleData")
  CALL OK(obj%plotOpts%dataScale(1)%chars() .EQ. "1.0" .AND. &
          obj%plotOpts%dataScale(2)%chars() .EQ. "2.0", &
          "plotOpts: dataScale")
END BLOCK

! Test 7: splot options
BLOCK
  CALL OK(obj%splotOpts%fill, "splotOpts: fill")
  CALL OK(obj%splotOpts%numLevels .EQ. 5, "splotOpts: numLevels")
  CALL OK(obj%splotOpts%discreteLevel, "splotOpts: discreteLevel")
  CALL OK(SIZE(obj%splotOpts%levels) .EQ. 3, "splotOpts: levels size")
  CALL OK(ABS(obj%splotOpts%levels(2) - 0.5_DFP) .LT. tol, &
          "splotOpts: levels(2)")
  CALL OK(obj%splotOpts%paletteName%chars() .EQ. "viridis", &
          "splotOpts: paletteName")
END BLOCK

END PROGRAM main
