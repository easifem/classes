! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

MODULE GnuPlot_Class
USE BaseMethod, ONLY: TOSTRING
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE String_Class, ONLY: String
USE StringUtility, ONLY: LowerCase
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

USE UserFunction_Class, ONLY: UserFunction_

USE GnuPlotOpt_Class, ONLY: DefaultGnuplotOpt_, GnuPlotAxis_, GnuPlotLabel_, &
                            GnuPlotOpt_, GnuPlotPlotOpts_, GnuPlotTick_, &
                            GnuPlotStyle_, GNUPLOT_MAX_CURVE_STYLES

IMPLICIT NONE

PRIVATE

PUBLIC :: GnuPlot_
PUBLIC :: GnuPlotPointer_
PUBLIC :: GetColorPaletteScript

CHARACTER(*), PARAMETER :: modName = 'Gnuplot_Class'
INTEGER(I4B), PARAMETER :: NOT_INITIALIZED = -32000
TYPE(DefaultGnuplotOpt_), PARAMETER :: defaultOpt = DefaultGnuplotOpt_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Class that draws plots by writing and running gnuplot scripts
!
! `GnuPlot_` collects the plot settings and the data, writes them to a
! gnuplot script file (`.plt`), and optionally runs gnuplot on it.
!
! A typical session has three steps.
!
! 1. Set options, for example with `SetTitle` or `SetFilename`.
! 2. Call a plot method, such as `plot`, `surf` or `contour`.
! 3. Call `DEALLOCATE` to finish the script and run gnuplot.
!
! The settings live in `opts`, a [[GnuPlotOpt_]] object.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Initiate_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/Plot_test_1.F90)
!   with a simple line plot

TYPE :: GnuPlot_
  LOGICAL(LGT) :: isInitiated = .FALSE.
  !! `.TRUE.` after `Initiate`, until `DEALLOCATE` ends the script

  TYPE(TxtFile_) :: pltfile
  !! The gnuplot script file that the object writes

  TYPE(GnuPlotOpt_) :: opts
  !! Plot options: file name, terminal, labels, limits and flags

  TYPE(String), ALLOCATABLE :: plotCommand(:)
  !! The `plot` command text of each curve in the current plot.
  !! `SetPlotCommand` allocates it and makes it larger when necessary.

  INTEGER(I4B) :: addPlotCount = 0
  !! Number of curves added to the current plot so far

CONTAINS

  !! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  FINAL :: obj_Finalize

  !! plot lines
  PROCEDURE, PUBLIC, PASS(obj) :: multiplot => obj_multiplot
  PROCEDURE, PUBLIC, PASS(obj) :: plot1 => obj_plot1
  PROCEDURE, PUBLIC, PASS(obj) :: addPlot => obj_addPlot
  PROCEDURE, PUBLIC, PASS(obj) :: plot2 => obj_plot2
  PROCEDURE, PUBLIC, PASS(obj) :: plot3 => obj_plot3
  PROCEDURE, PUBLIC, PASS(obj) :: plotFunc1 => obj_plotFunc1
  PROCEDURE, PUBLIC, PASS(obj) :: plotFunc2 => obj_plotFunc2
  PROCEDURE, PUBLIC, PASS(obj) :: plotFunc3 => obj_plotFunc3
  GENERIC, PUBLIC :: plot => plot1, plot2, plot3, &
    plotFunc1, plotFunc2, plotFunc3

  PROCEDURE, PUBLIC, PASS(obj) :: plotData1 => obj_plotData1
  GENERIC, PUBLIC :: plotData => plotData1

  !! 3d line plot
  PROCEDURE, PUBLIC, PASS(obj) :: plot3d_1 => obj_plot3d_vvv
  GENERIC, PUBLIC :: plot3d => plot3d_1

  !! surface plot
  PROCEDURE, PUBLIC, PASS(obj) :: surf1 => obj_surf1
  GENERIC, PUBLIC :: surf => surf1

  !! contour plot
  PROCEDURE, PUBLIC, PASS(obj) :: contour1 => obj_contour1
  PROCEDURE, PUBLIC, PASS(obj) :: contour2 => obj_contour2
  PROCEDURE, PUBLIC, PASS(obj) :: contour3 => obj_contour3
  GENERIC, PUBLIC :: contour => contour1, contour2, contour3

  ! @misc
  PROCEDURE, PUBLIC, PASS(obj) :: RunScript => obj_RunScript
  PROCEDURE, PUBLIC, PASS(obj) :: animationStart => obj_animationStart
  PROCEDURE, PUBLIC, PASS(obj) :: animationShow => obj_animationShow

  ! @UtilityMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetPlotCommand => obj_SetPlotCommand
  PROCEDURE, PUBLIC, PASS(obj) :: WritePlotSetup => obj_WritePlotSetup
  PROCEDURE, PUBLIC, PASS(obj) :: WriteDataBlock => obj_writeDataBlock_xy

  ! @TomlMethods
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1

  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2

  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2

  ! @Set method through GnuplotOpt_
  PROCEDURE, PUBLIC, PASS(obj) :: SetTerm => obj_SetTerm

  PROCEDURE, PUBLIC, PASS(obj) :: SetTitle => obj_SetTitle

  PROCEDURE, PUBLIC, PASS(obj) :: SetAxisLabel => obj_SetAxisLabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetXLabel => obj_setxlabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetX2Label => obj_setx2label
  PROCEDURE, PUBLIC, PASS(obj) :: Setylabel => obj_setylabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetY2Label => obj_sety2label
  PROCEDURE, PUBLIC, PASS(obj) :: SetZLabel => obj_SetZLabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetCBLabel => obj_SetCBLabel

  PROCEDURE, PUBLIC, PASS(obj) :: SetAxisLim => obj_SetAxisLim
  PROCEDURE, PUBLIC, PASS(obj) :: SetXLim => obj_SetXLim
  PROCEDURE, PUBLIC, PASS(obj) :: SetX2Lim => obj_SetX2Lim
  PROCEDURE, PUBLIC, PASS(obj) :: SetYLim => obj_SetYLim
  PROCEDURE, PUBLIC, PASS(obj) :: SetY2Lim => obj_SetY2Lim
  PROCEDURE, PUBLIC, PASS(obj) :: SetZLim => obj_SetZLim
  PROCEDURE, PUBLIC, PASS(obj) :: SetCBLim => obj_SetCBLim

  PROCEDURE, PUBLIC, PASS(obj) :: SetPlotScale => obj_SetPlotScale
  PROCEDURE, PUBLIC, PASS(obj) :: SetXScale => obj_SetXScale
  PROCEDURE, PUBLIC, PASS(obj) :: SetX2Scale => obj_SetX2Scale
  PROCEDURE, PUBLIC, PASS(obj) :: SetYScale => obj_SetYScale
  PROCEDURE, PUBLIC, PASS(obj) :: SetY2Scale => obj_SetY2Scale
  PROCEDURE, PUBLIC, PASS(obj) :: SetZScale => obj_SetZScale
  PROCEDURE, PUBLIC, PASS(obj) :: SetCBScale => obj_SetCBScale

  PROCEDURE, PUBLIC, PASS(obj) :: SetFilename => obj_SetFilename
  PROCEDURE, PUBLIC, PASS(obj) :: SetOutput => obj_SetOutput
  PROCEDURE, PUBLIC, PASS(obj) :: SetCommandLine => obj_SetCommandLine
  PROCEDURE, PUBLIC, PASS(obj) :: SetOptions => obj_SetOptions
  PROCEDURE, PUBLIC, PASS(obj) :: SetScripts => obj_SetScripts

  PROCEDURE, PUBLIC, PASS(obj) :: Reset => obj_Reset
  PROCEDURE, PUBLIC, PASS(obj) :: SetUseDefaultPreset => &
    obj_SetUseDefaultPreset
  PROCEDURE, PUBLIC, PASS(obj) :: SetPreset => obj_SetPreset
  !! Select a figure preset by its name
  PROCEDURE, PUBLIC, PASS(obj) :: SetPanelLabel => obj_SetPanelLabel
  !! Set the text after the letter in the label of the next panel

END TYPE GnuPlot_

!----------------------------------------------------------------------------
!                                                              GnuPlotPointer
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Pointer wrapper of [[GnuPlot_]]
!
! Use it to build arrays of pointers to `GnuPlot_` objects.

TYPE :: GnuPlotPointer_
  CLASS(GnuPlot_), POINTER :: ptr => NULL()
  !! Pointer to a `GnuPlot_` object; null by default
END TYPE GnuPlotPointer_

!----------------------------------------------------------------------------
!                                             Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-06
! summary: Opens the gnuplot script file and writes its header
!
! This routine starts a new plot script.
! If the script file is already open, it does nothing.
!
! It does the following steps.
!
! 1. Opens the file `obj%opts%filename` with the extension `.plt`.
!    It replaces an existing file of that name.
! 2. Writes the terminal and output settings.
! 3. Writes the style of the figure preset.
! 4. Writes the multiplot layout, if `obj%opts%setMultiplot` is true.
!
! A new object has the figure preset `"default"`; see
! [[GnuPlot_:SetPreset]]. The script makes a PDF file of the size of the
! preset. If you gave no output name, the PDF file has the name of the
! script. If you called `SetTerm`, the script uses your terminal and its
! size.
!
! With the preset `"none"`, step 1 writes your terminal (or `wxt`), and
! step 3 writes the old default style if `obj%opts%useDefaultPreset` is
! true.
!
! The routine raises a warning if the figure is higher than 23 cm, because
! it then does not fit on a page.
!
! If `obj%opts%runAfterWrite` is true and you gave no command line, it
! uses the default command line.
! In animation mode, it also advances the frame index by one.
!
! The plot methods call this routine, so you need not call it yourself.
!
! Changes:
!   - 2025-02-21
!   - 2026-12-24: a new object has the preset `"default"`
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Initiate_test_1.F90)
!
! See also: [[GnuPlot_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-06-06
! summary: Finishes the script, closes the file and runs gnuplot
!
! This routine ends a plot.
! If the object is not initiated, it does nothing.
!
! The behaviour depends on the mode.
!
! - In animation mode, it writes a `pause` line and returns.
!   The script stays open for the next frame.
! - In multiplot mode, it returns at once unless the last panel
!   is complete.
! - Otherwise, it closes the script file.
!   If `obj%opts%pauseAfterDraw` is true, it first adds lines that wait
!   for a key press and reload the script.
!   If `obj%opts%runAfterWrite` is true, it then runs the command line
!   `obj%opts%commandline` on the script. With `pauseAfterDraw`, it runs
!   the default command without `--persist`.
!
! The routine does not change `obj%opts%commandline`.
!
! After the routine closes the script, `obj%isInitiated` is `.FALSE.`.
!
! @note
! Gnuplot runs here, not in the finalizer. Call this routine when the
! plot is complete. To end a plot without running gnuplot, first call
! `SetCommandLine("")`.
! @endnote
!
! Changes:
!   - 2025-02-21
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Initiate_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/Deallocate_test_1.F90)
!   with `pauseAfterDraw`
!
! See also: [[GnuPlot_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Finalize@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2025-05-07
! summary: Finalizer of `GnuPlot_`; it does nothing
!
! The finalizer is empty on purpose.
! Calling `DEALLOCATE` here would run gnuplot a second time.
! Call [[GnuPlot_:DEALLOCATE]] yourself to finish a plot.
!
! If the script file is still open when the object goes out of scope,
! the finalizer of `obj%pltfile` closes it.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Finalize_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Finalize(obj)
    TYPE(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
  END SUBROUTINE obj_Finalize
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Display@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-06
! summary: Displays the state and the settings of the object
!
! This routine prints `msg` and the heading `#GNUPLOT CLASS`. Then it
! prints:
!
! - `isInitiated` and `addPlotCount`,
! - whether the script file is open,
! - the plot options; see [[GnuPlotOpt_:Display]].
!
! Changes:
!   - 2026-12-17: prints the object (it printed only `msg`)
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Initiate_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(GnuPlot_), INTENT(IN) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: msg
    !! Message to print
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! Unit number of the output file
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                  multiplot@MultiPlotMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Starts a multiplot with a grid of panels
!
! This routine puts several plots in one figure.
! It sets the grid size to `dims`, starts at the first panel, and opens
! the script file.
!
! Call a plot method once for each panel.
!
! Gnuplot does not support inline data in a multiplot. So the line plots
! write their data to named data blocks (`$data1`, `$data2`, ...).
! The legend of a curve without a title shows this name.
!
! With a figure preset, all panels have the same size and the routine
! computes the height of the figure from the number of rows.
! Each panel gets a label: (a), (b), and so on.
! If `shareX` is true, only the last row has numbers and a label on the
! x axis. If `shareY` is true, only the first column has them on the
! y axis.
!
! @note
! `shareX` and `shareY` have an effect only with a figure preset. They do
! not set the limits. Give all panels the same limits yourself.
! @endnote
!
! @note
! Multiplot does not work with animation. The routine raises an error if
! an animation is running.
! @endnote
!
! Changes:
!   - 2026-12-23: adds `shareX` and `shareY`
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Multiplot_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/Multiplot_test_2.F90)
!   with several curves in each panel
! - [test 3](|classes|GnuPlot/examples/SetPreset_test_1.F90)
!   with a figure preset and shared axes
!
! See also: [[GnuPlot_:animationStart]], [[GnuPlot_:SetPreset]],
! [[GnuPlot_:SetPanelLabel]]

INTERFACE
  MODULE SUBROUTINE obj_multiplot(obj, dims, shareX, shareY)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    INTEGER(I4B), INTENT(IN) :: dims(2)
    !! Grid size: `dims(1)` rows and `dims(2)` columns
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: shareX
    !! If true, all rows share the x axis. Default is `.FALSE.`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: shareY
    !! If true, all columns share the y axis. Default is `.FALSE.`.
  END SUBROUTINE obj_multiplot
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Plot@PlotMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-08
! summary: Plots up to four curves of `y` against `x`
!
! This routine draws one to four curves in one figure.
! It then finishes the plot and runs gnuplot.
!
! You must give the first curve, `x1` and `y1`.
! The routine raises an error if the size of `y1` differs from the size
! of `x1`.
!
! The other curves are optional.
! The routine draws curve `k` when `xk` and `yk` are both present
! and have the same size. Otherwise, it skips that curve without a
! message.
!
! Changes:
!   - 2025-02-18
!   - 2026-12-17: `y1` is required (it was optional)
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Plot_test_1.F90)
! - [test 4](|classes|GnuPlot/examples/Plot_test_4.F90)
!   skips a curve
!
! See also: [[GnuPlot_:plot2]], [[GnuPlot_:AddPlot]]

INTERFACE
  MODULE SUBROUTINE obj_plot1(obj, x1, y1, ls1, axes1, &
                              x2, y2, ls2, axes2, &
                              x3, y3, ls3, axes3, &
                              x4, y4, ls4, axes4)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: x1(:)
    !! x values of curve 1
    REAL(DFP), INTENT(IN) :: y1(:)
    !! y values of curve 1, `SIZE(y1) = SIZE(x1)`
    CHARACTER(*), INTENT(IN), OPTIONAL :: ls1
    !! Line specification of curve 1, for example `"w l"`
    CHARACTER(*), INTENT(IN), OPTIONAL :: axes1
    !! Axes of curve 1, for example `"x1y2"`
    REAL(DFP), INTENT(IN), DIMENSION(:), OPTIONAL :: x2
    !! x values of curve 2
    REAL(DFP), INTENT(IN), DIMENSION(:), OPTIONAL :: y2
    !! y values of curve 2, `SIZE(y2) = SIZE(x2)`
    CHARACTER(*), INTENT(IN), OPTIONAL :: ls2
    !! Line specification of curve 2
    CHARACTER(*), INTENT(IN), OPTIONAL :: axes2
    !! Axes of curve 2
    REAL(DFP), INTENT(IN), DIMENSION(:), OPTIONAL :: x3
    !! x values of curve 3
    REAL(DFP), INTENT(IN), DIMENSION(:), OPTIONAL :: y3
    !! y values of curve 3, `SIZE(y3) = SIZE(x3)`
    CHARACTER(*), INTENT(IN), OPTIONAL :: ls3
    !! Line specification of curve 3
    CHARACTER(*), INTENT(IN), OPTIONAL :: axes3
    !! Axes of curve 3
    REAL(DFP), INTENT(IN), DIMENSION(:), OPTIONAL :: x4
    !! x values of curve 4
    REAL(DFP), INTENT(IN), DIMENSION(:), OPTIONAL :: y4
    !! y values of curve 4, `SIZE(y4) = SIZE(x4)`
    CHARACTER(*), INTENT(IN), OPTIONAL :: ls4
    !! Line specification of curve 4
    CHARACTER(*), INTENT(IN), OPTIONAL :: axes4
    !! Axes of curve 4
  END SUBROUTINE obj_plot1
END INTERFACE

!----------------------------------------------------------------------------
!                                                         AddPlot@PlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2026-12-13
! summary: Adds one curve to the figure, one call per curve
!
! This routine writes `x` and `y` to a CSV data file and adds a curve
! that reads this file. The data file is in the folder of the script
! file `obj%opts%filename`. Its name is `dataFileName`, then the
! number of the curve, then `.csv`.
!
! Use it as follows.
!
! 1. Call it with `append` true, the default, for every curve except
!    the last. The script stays open.
! 2. Call it with `append` set to `.FALSE.` for the last curve. This
!    call finishes the plot, runs gnuplot, and restarts the curve count.
!
! If `SIZE(x)` differs from `SIZE(y)`, the routine raises a warning and
! does nothing.
!
! Changes:
!   - 2026-12-17: `y` is required (it was optional)
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/AddPlot_test_1.F90)
!
! See also: [[GnuPlot_:plot1]]

INTERFACE
  MODULE SUBROUTINE obj_AddPlot(obj, x, y, ls, axes, append, dataFileName)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x values of the curve
    REAL(DFP), INTENT(IN) :: y(:)
    !! y values of the curve, `SIZE(y) = SIZE(x)`
    CHARACTER(*), INTENT(IN), OPTIONAL :: ls
    !! Line specification of the curve, for example `"w l"`
    CHARACTER(*), INTENT(IN), OPTIONAL :: axes
    !! Axes of the curve, for example `"x1y2"`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: append
    !! If true, more curves will follow. Default is `.TRUE.`.
    CHARACTER(*), INTENT(IN), OPTIONAL :: dataFileName
    !! Start of the data file name. Default is `"data"`.
  END SUBROUTINE obj_AddPlot
END INTERFACE

!----------------------------------------------------------------------------
!                                                           plot2@PlotMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-08
! summary: Plots each column of `ymat` against the vector `xv`
!
! This routine draws one curve for each column of `ymat`.
! All curves share the x values in `xv`.
! It then finishes the plot and runs gnuplot.
!
! The routine raises an error if `SIZE(xv)` differs from the number of
! rows of `ymat`.
!
! To give each curve its own line style, separate the styles in `lspec`
! with semicolons, for example `"w l;w p"`.
! If there are fewer styles than curves, the styles repeat in order.
!
! Changes:
!   - 2025-02-18
!
! Examples
!
! - [test 2](|classes|GnuPlot/examples/Plot_test_2.F90)
! - [test 5](|classes|GnuPlot/examples/Plot_test_5.F90)
!   without `lspec`
!
! See also: [[GnuPlot_:plot1]], [[GnuPlot_:plot3]]

INTERFACE
  MODULE SUBROUTINE obj_plot2(obj, xv, ymat, lspec)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: xv(:)
    !! x values shared by all curves
    REAL(DFP), INTENT(IN) :: ymat(:, :)
    !! y values, one curve per column, `SIZE(ymat, 1) = SIZE(xv)`
    TYPE(String), INTENT(IN), OPTIONAL :: lspec
    !! Line styles of the curves, separated by semicolons
  END SUBROUTINE obj_plot2
END INTERFACE

!----------------------------------------------------------------------------
!                                                         plot3@PlotMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-08
! summary: Plots column `j` of `ymat` against column `j` of `xmat`
!
! This routine draws one curve for each column pair.
! Each curve has its own x values.
! It then finishes the plot and runs gnuplot.
!
! The routine raises an error if `xmat` and `ymat` differ in shape.
!
! To give each curve its own line style, separate the styles in `lspec`
! with semicolons, for example `"w l;w p"`.
! If there are fewer styles than curves, the styles repeat in order.
!
! Changes:
!   - 2025-02-18
!
! Examples
!
! - [test 3](|classes|GnuPlot/examples/Plot_test_3.F90)
! - [test 5](|classes|GnuPlot/examples/Plot_test_5.F90)
!   without `lspec`
!
! See also: [[GnuPlot_:plot1]], [[GnuPlot_:plot2]]

INTERFACE
  MODULE SUBROUTINE obj_plot3(obj, xmat, ymat, lspec)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: xmat(:, :)
    !! x values, one curve per column
    REAL(DFP), INTENT(IN) :: ymat(:, :)
    !! y values, same shape as `xmat`
    TYPE(String), INTENT(IN), OPTIONAL :: lspec
    !! Line styles of the curves, separated by semicolons
  END SUBROUTINE obj_plot3
END INTERFACE

!----------------------------------------------------------------------------
!                                                  plot_func1@PlotMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Plots a scalar function on a uniform grid of points
!
! This routine evaluates `yFunc` at `np` points from `xMin` to `xMax`.
! The points have a constant step.
! It then plots the values as one curve.
!
! The routine raises an error if `yFunc` does not return a single
! value.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/PlotFunc_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/PlotFunc_test_2.F90)
!   without `np`
!
! See also: [[GnuPlot_:plotFunc2]], [[GnuPlot_:plot1]]

INTERFACE
  MODULE SUBROUTINE obj_plotFunc1(obj, yFunc, xMin, xMax, np, lspec)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    TYPE(UserFunction_), INTENT(INOUT) :: yFunc
    !! Scalar function of one argument
    REAL(DFP), INTENT(IN) :: xMin
    !! First point
    REAL(DFP), INTENT(IN) :: xMax
    !! Last point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: np
    !! Number of points. Default is 50.
    TYPE(String), INTENT(IN), OPTIONAL :: lspec
    !! Line specification of the curve, for example `"w lp"`
  END SUBROUTINE obj_plotFunc1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      plot_func2@PlotMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Plots a scalar function at the given points
!
! This routine evaluates `yFunc` at each value of `xVec`.
! It then plots the values as one curve.
!
! The routine raises an error if `yFunc` does not return a single
! value.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/PlotFunc_test_1.F90)
!
! See also: [[GnuPlot_:plotFunc1]], [[GnuPlot_:plot1]]

INTERFACE
  MODULE SUBROUTINE obj_plotFunc2(obj, yFunc, xVec, lspec)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    TYPE(UserFunction_), INTENT(INOUT) :: yFunc
    !! Scalar function of one argument
    REAL(DFP), INTENT(IN) :: xVec(:)
    !! Points where the routine evaluates `yFunc`
    TYPE(String), INTENT(IN), OPTIONAL :: lspec
    !! Line specification of the curve, for example `"w lp"`
  END SUBROUTINE obj_plotFunc2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-31
! summary: Plots a curve whose x and y come from two-argument functions
!
! This routine builds the points `(x(i), y(i))` and plots them.
! For point `i`, it calls the functions with the two arguments
! `argVec1(i)` and `argVec2(i)`.
!
! - If `xFunc` and `yFunc` are both associated, `x(i)` is the value of
!   `xFunc` and `y(i)` is the value of `yFunc`.
! - If you give `xFunc` but not `yFunc`, `x(i)` is the value of `xFunc`
!   and `y(i)` is `argVec2(i)`.
! - If you give `yFunc` but not `xFunc`, `x(i)` is `argVec1(i)` and
!   `y(i)` is the value of `yFunc`.
! - If you give neither function, the routine plots `argVec2` against
!   `argVec1`.
!
! `argVec1` and `argVec2` must have the same size.
! Each function must return one value.
! A function that is absent or a null pointer counts as not given.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/PlotFunc_test_1.F90)
! - [test 3](|classes|GnuPlot/examples/PlotFunc_test_3.F90)
!   with only `yFunc`, and without `lspec`
!
! See also: [[GnuPlot_:plotFunc1]], [[GnuPlot_:plotFunc2]]

INTERFACE
  MODULE SUBROUTINE obj_plotFunc3(obj, xFunc, yFunc, argVec1, argVec2, &
                                  lspec)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    TYPE(UserFunction_), OPTIONAL, POINTER, INTENT(INOUT) :: xFunc
    !! Scalar function that gives the x values
    TYPE(UserFunction_), OPTIONAL, POINTER, INTENT(INOUT) :: yFunc
    !! Scalar function that gives the y values
    REAL(DFP), INTENT(IN) :: argVec1(:)
    !! First argument of the functions, one value per point
    REAL(DFP), INTENT(IN) :: argVec2(:)
    !! Second argument of the functions, `SIZE(argVec2) = SIZE(argVec1)`
    TYPE(String), INTENT(IN), OPTIONAL :: lspec
    !! Line specification of the curve, for example `"w lp"`
  END SUBROUTINE obj_plotFunc3
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-02-18
! summary: Plots `ydata` against `xdata` and saves a PNG file
!
! This routine draws one line plot and writes it to `filename.png`.
! It also writes the script to `filename.plt`.
!
! If `xlim` or `ylim` is absent, the limit is the data range widened
! by 10 percent on each side. For constant data, it is the value
! widened by 10 percent, or by 0.1 when the value is zero.
!
! The terminal is `pngcairo`. If you called `SetTerm`, the routine keeps
! your terminal size and font.
!
! The routine uses its own file name, output, terminal type, and x and y
! axis settings for this plot only. After the plot, `obj%opts` has your
! settings again.
!
! Changes:
!   - 2026-12-17: keeps the settings of `obj%opts` (it reset them)
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/PlotData_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_plotData1(obj, filename, xdata, ydata, &
                                  xlim, ylim, xlabel, ylabel)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: filename
    !! File name without extension.
    !! The routine adds `.plt` and `.png`.
    REAL(DFP), INTENT(IN) :: xdata(:)
    !! x values
    REAL(DFP), INTENT(IN) :: ydata(:)
    !! y values, `SIZE(ydata) = SIZE(xdata)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xlim(2)
    !! Lower and upper limit of the x axis
    REAL(DFP), OPTIONAL, INTENT(IN) :: ylim(2)
    !! Lower and upper limit of the y axis
    CHARACTER(*), OPTIONAL, INTENT(IN) :: xlabel
    !! Label of the x axis. Default is `"x"`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: ylabel
    !! Label of the y axis. Default is `"y"`.
  END SUBROUTINE obj_plotData1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 plot3d
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Draws a line in 3D from the vectors `x`, `y` and `z`
!
! This routine writes the points to a gnuplot data block, draws them
! with `splot`, and runs gnuplot.
!
! - If `y` and `z` are both present, it draws the points
!   `(x(i), y(i), z(i))`.
! - If `y` and `z` are absent, it draws the points `(i, x(i), 0)`.
!
! The routine raises an error if `y` is present but `z` is not.
! If `z` is present but `y` is not, it ignores `z`.
! The vectors must have the same size.
!
! If `paletteName` is present, the routine writes that colour palette
! and turns on `pm3d`.
!
! @note
! This routine finishes the plot. Gnuplot runs before it returns.
! @endnote
!
! Changes:
!   - 2025-02-21
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Plot3d_test_1.F90)
!
! See also: [[GnuPlot_:surf1]]

INTERFACE
  MODULE SUBROUTINE obj_plot3d_vvv(obj, x, y, z, lspec, paletteName)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x coordinates, or the values to plot when `y` is absent
    REAL(DFP), OPTIONAL, INTENT(IN) :: y(:)
    !! y coordinates, `SIZE(y) = SIZE(x)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: z(:)
    !! z coordinates, `SIZE(z) = SIZE(x)`
    CHARACTER(*), INTENT(IN), OPTIONAL :: lspec
    !! Gnuplot options placed after `splot`, for example `"w lp"`.
    !! Default is `" with lines"`.
    CHARACTER(*), INTENT(IN), OPTIONAL :: paletteName
    !! Name of the colour palette, see [[GetColorPaletteScript]]
  END SUBROUTINE obj_plot3d_vvv
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       surf
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Draws a surface plot of gridded data with `splot`
!
! This routine writes the grid to a gnuplot data block, draws it with
! `splot`, and runs gnuplot.
!
! - If `y` and `z` are both present, it draws the points
!   `(x(i, j), y(i, j), z(i, j))`.
! - If `y` and `z` are absent, it draws the points `(i, j, x(i, j))`.
!   Here `x` holds the heights of the surface.
!
! The routine raises an error if `y` is present but `z` is not.
!
! If you pass `paletteName`, the surface uses that colour palette.
!
! Changes:
!   - 2025-02-21
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Surf_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/Surf_test_2.F90)
!   with only `x`
!
! See also: [[GnuPlot_:contour1]], [[GetColorPaletteScript]]

INTERFACE
  MODULE SUBROUTINE obj_surf1(obj, x, y, z, lspec, paletteName)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinates of the grid points.
    !! If `y` and `z` are absent, the heights of the surface.
    REAL(DFP), OPTIONAL, INTENT(IN) :: y(:, :)
    !! y coordinates, same shape as `x`
    REAL(DFP), OPTIONAL, INTENT(IN) :: z(:, :)
    !! z coordinates, same shape as `x`
    CHARACTER(*), INTENT(IN), OPTIONAL :: lspec
    !! Line specification added to the `splot` command
    CHARACTER(*), INTENT(IN), OPTIONAL :: paletteName
    !! Name of the colour palette, see [[GetColorPaletteScript]].
    !! If absent, the surface uses no palette.
  END SUBROUTINE obj_surf1
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-06
! summary: Draws contour lines of gridded data, seen from above
!
! This routine writes the grid to a gnuplot data block.
! It draws the contour lines in map view with `splot`.
! Then it runs gnuplot.
!
! - If `y` and `z` are both present, the data points are
!   `(x(i, j), y(i, j), z(i, j))`.
! - If `y` and `z` are absent, the data points are `(i, j, x(i, j))`.
!
! Give `y` and `z` together. If one of them is absent, a debug build
! raises an error, and the routine ignores the other one.
!
! The contour levels come from `obj%opts%splotOpts`.
! If `discreteLevel` is true, it uses the values in `levels`.
! Otherwise, it uses `numLevels` levels.
!
! With a colour map preset, such as `"paper_cmap_1"`, the figure is a
! smooth colour map with thin grey contour lines and a colour bar. The
! argument `lspec` replaces the style of the lines.
! The preset `"default"` of a new object does the same outside a
! multiplot. With any preset, the default palette is `"lapaz"`.
! See [[GnuPlot_:SetPreset]].
!
! Changes:
!   - 2026-12-23: Draws a colour map with a colour map preset
!   - 2026-12-24: Draws a colour map with the preset `"default"`
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Contour_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/SetPreset_test_2.F90)
!   with a colour map preset
! - [test 3](|classes|GnuPlot/examples/Contour_test_3.F90)
!   with `y` but without `z`
!
! See also: [[GnuPlot_:contour2]], [[GnuPlot_:contour3]],
! [[GnuPlot_:surf1]]

INTERFACE
  MODULE SUBROUTINE obj_contour1(obj, x, y, z, lspec, &
                                 paletteName, fill)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinates of the grid points.
    !! If `y` and `z` are absent, the values to contour.
    REAL(DFP), INTENT(IN), OPTIONAL :: y(:, :)
    !! y coordinates, same shape as `x`
    REAL(DFP), INTENT(IN), OPTIONAL :: z(:, :)
    !! Values to contour, same shape as `x`
    CHARACTER(*), INTENT(IN), OPTIONAL :: lspec
    !! Line specification added to the `splot` command
    CHARACTER(*), INTENT(IN), OPTIONAL :: paletteName
    !! Name of the colour palette, see [[GetColorPaletteScript]].
    !! Default is `obj%opts%splotOpts%paletteName`.
    !! If that is empty, the plot uses no palette.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: fill
    !! If true, the plot fills the areas between the contour lines.
    !! Default is `obj%opts%splotOpts%fill`.
  END SUBROUTINE obj_contour1
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-06
! summary: Draws contour lines of values given on a grid of two vectors
!
! This routine builds the grid points `(x(i), y(j))` from the vectors
! `x` and `y`. It then draws the contour lines of `z(i, j)` in the same
! way as [[GnuPlot_:contour1]].
!
! Changes:
!   - 2026-12-17: `z` is required (it was optional)
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Contour_test_1.F90)
!
! See also: [[GnuPlot_:contour1]]

INTERFACE
  MODULE SUBROUTINE obj_contour2(obj, x, y, z, lspec, &
                                 paletteName, fill)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x coordinates of the grid lines
    REAL(DFP), INTENT(IN) :: y(:)
    !! y coordinates of the grid lines
    REAL(DFP), INTENT(IN) :: z(:, :)
    !! Values to contour, `z(i, j)` belongs to `(x(i), y(j))`.
    !! Shape is `SIZE(x)` by `SIZE(y)`.
    CHARACTER(*), INTENT(IN), OPTIONAL :: lspec
    !! Line specification added to the `splot` command
    CHARACTER(*), INTENT(IN), OPTIONAL :: paletteName
    !! Name of the colour palette, see [[GetColorPaletteScript]].
    !! Default is `obj%opts%splotOpts%paletteName`.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: fill
    !! If true, the plot fills the areas between the contour lines.
    !! Default is `obj%opts%splotOpts%fill`.
  END SUBROUTINE obj_contour2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-04-11
! summary: Draws the contour lines of two data sets in one figure
!
! This routine writes two gnuplot data blocks, `$xyz1` and `$xyz2`.
! Each block holds one data set, in the same layout as
! [[GnuPlot_:contour1]].
! The contour levels, palette and fill work as in `contour1`.
!
! One `splot` command draws both blocks. `lspec1` belongs to the first
! block and `lspec2` to the second one.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/Contour_test_2.F90)
!   checks the data blocks and the `splot` command
!
! See also: [[GnuPlot_:contour1]]

INTERFACE
  MODULE SUBROUTINE obj_contour3(obj, x1, y1, z1, x2, y2, z2, &
                                 lspec1, lspec2, paletteName, fill)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(in) :: x1(:, :), x2(:, :)
    !! x coordinates of data sets 1 and 2.
    !! If `y` and `z` of a set are absent, the values to contour.
    REAL(DFP), INTENT(in), OPTIONAL :: y1(:, :), y2(:, :)
    !! y coordinates of data sets 1 and 2, same shape as `x1`, `x2`
    REAL(DFP), INTENT(in), OPTIONAL :: z1(:, :), z2(:, :)
    !! Values to contour of data sets 1 and 2, same shape as `x1`, `x2`
    CHARACTER(*), INTENT(in), OPTIONAL :: lspec1, lspec2
    !! Line specifications of data sets 1 and 2
    CHARACTER(*), INTENT(in), OPTIONAL :: paletteName
    !! Name of the colour palette, see [[GetColorPaletteScript]].
    !! Default is `obj%opts%splotOpts%paletteName`.
    LOGICAL(LGT), INTENT(in), OPTIONAL :: fill
    !! If true, the plot fills the areas between the contour lines.
    !! Default is `obj%opts%splotOpts%fill`.
  END SUBROUTINE obj_contour3
END INTERFACE

!----------------------------------------------------------------------------
!                                               SetPlotCommand@UtilityMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-05-05
! summary: Builds the gnuplot `plot` text of one curve
!
! This routine stores the `plot` text of curve number `order` in
! `obj%plotCommand(order)`. The plot routines write these texts later.
!
! - For `order = 1`, the text starts with `plot`.
! - For a larger `order`, the text starts with a comma, so that it
!   continues the `plot` command of the first curve.
!
! The text holds the data source, the optional `using` part, the line
! specification and the optional `axes` part.
! If `obj%opts%plotOpts%scaleData` is true, the `using` part multiplies
! the two columns by `obj%opts%plotOpts%dataScale`.
!
! With a figure preset, curve `order` gets curve style `order`. The five
! styles repeat. If `lspec` has a line style or a line type, the routine
! keeps it. Other properties in `lspec`, such as `lw`, change the style.
!
! If `axes` is not one of the four values below, the routine raises a
! warning and leaves the `axes` part out.
!
! Changes:
!   - 2026-12-17: the number of curves has no limit (it was 20)
!   - 2026-12-23: adds the curve style of a figure preset
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetPlotCommand_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/SetPlotCommand_test_2.F90)
!   with more than 20 curves
!
! See also: [[GnuPlot_:WritePlotSetup]], [[GnuPlot_:WriteDataBlock]]

INTERFACE
  MODULE SUBROUTINE obj_SetPlotCommand(obj, order, lspec, axes, &
                                       dataBlockName)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    INTEGER(I4B), INTENT(IN) :: order
    !! Index of the curve, starting from 1.
    !! If it exceeds the size of `obj%plotCommand`, the array grows.
    CHARACTER(*), INTENT(IN), OPTIONAL :: lspec
    !! Line specification of the curve, for example `"w l"`.
    !! Default is empty.
    CHARACTER(*), INTENT(IN), OPTIONAL :: axes
    !! Axes of the curve: `"x1y1"`, `"x1y2"`, `"x2y1"` or `"x2y2"`.
    !! The case does not matter.
    !! If absent or empty, the text has no `axes` part.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: dataBlockName
    !! Name of the data block to plot, for example `"$data"`.
    !! Default is `"-"`, which means inline data.
  END SUBROUTINE obj_SetPlotCommand
END INTERFACE

!----------------------------------------------------------------------------
!                                               WritePlotSetup@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary: Writes the stored settings to the gnuplot script file
!
! This routine writes the settings of `obj%opts` to the open script
! file, in this order.
!
! 1. The data style, if you gave one.
! 2. The extra option lines, if any.
! 3. The plot title, if you gave one.
! 4. The labels of the x, y, z, x2, y2 and colorbar axes, if you gave
!    them.
! 5. The range or scale of each axis that you changed. If you set a
!    scale but no limits, gnuplot chooses the range.
!
! With a figure preset, it also writes the ticks of the axes. In a
! multiplot, it writes the label of the panel and hides the shared axes.
!
! The plot routines call it before they write the data.
!
! @note
! Call `Initiate` first, so that the script file is open.
! @endnote
!
! Changes:
!   - 2025-12-22
!   - 2026-12-23: writes the settings of a figure preset
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/WritePlotSetup_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/WritePlotSetup_test_2.F90)
!   log scale with and without limits
!
! See also: [[GnuPlot_:SetTitle]], [[GnuPlot_:SetOptions]]

INTERFACE
  MODULE SUBROUTINE obj_WritePlotSetup(obj)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
  END SUBROUTINE obj_WritePlotSetup
END INTERFACE

!----------------------------------------------------------------------------
!                                               write_xydata@UtilityMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-02-21
! summary: Writes the points of one curve to the script file
!
! This routine writes one line `x(i) y(i)` for each point.
! It then writes a line with `e`, which ends the inline data of one
! curve in gnuplot.
!
! With `blockName`, it writes a named data block instead. The block
! starts with `blockName << EOD` and ends with `EOD`. Write it before
! the `plot` command that uses it.
!
! @note
! `y` must have at least `SIZE(x)` values. The routine does not check
! this.
! @endnote
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/WriteDataBlock_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/WriteDataBlock_test_2.F90)
!   with a named data block
!
! See also: [[GnuPlot_:SetPlotCommand]]

INTERFACE
  MODULE SUBROUTINE obj_WriteDataBlock_xy(obj, x, y, blockName)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x values of the points
    REAL(DFP), INTENT(IN) :: y(:)
    !! y values of the points
    CHARACTER(*), OPTIONAL, INTENT(IN) :: blockName
    !! Name of the data block, for example `"$data"`.
    !! If absent, the routine writes inline data.
  END SUBROUTINE obj_WriteDataBlock_xy
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetColorPalette
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Returns the gnuplot lines that define a colour palette
!
! This function returns the gnuplot `set palette defined` command of
! the palette called `paletteName`. The colours are hex codes.
! The result has several lines. You can write it to a script file.
!
! The names are `set1`, `set2`, `set3`, `palette1`, `palette2`,
! `paired`, `dark2`, `accent`, `jet`, `lapaz`, `batlow`, `vik` and
! `roma`. The case does not matter.
!
! `lapaz` and `batlow` are for values that grow in one direction. `vik`
! and `roma` are for values around zero. They need equal limits of the
! colour bar, for example -10 and 10, so that zero has the middle colour.
!
! For any other name, the function prints a message and returns a
! single blank. Gnuplot then uses its default palette.
!
! The function is public, so a program can read the colours of a palette
! from the result, for example to colour its own polygons.
!
! The palettes come from Anna Schnider (https://github.com/aschn) and
! Hagen Wierstorf (https://github.com/hagenw). `lapaz`, `batlow`, `vik`
! and `roma` are the Scientific colour maps of Fabio Crameri
! (https://doi.org/10.5281/zenodo.1243862).
!
! Changes:
!   - 2026-12-23: Added `lapaz`, `batlow` and `roma`; `vik` has 17 colours
!     with a neutral middle
!   - 2026-12-24: The function is public
!
! Returns:
!   `paletteScript` : CHARACTER(:), ALLOCATABLE - gnuplot palette lines
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/GetColorPaletteScript_test_1.F90)
!
! See also: [[GnuPlot_:surf1]], [[GnuPlot_:contour1]]

INTERFACE
  MODULE FUNCTION GetColorPaletteScript(paletteName) RESULT(paletteScript)
    CHARACTER(*), INTENT(IN) :: paletteName
    !! Name of the palette
    CHARACTER(:), ALLOCATABLE :: paletteScript
    !! Gnuplot lines that define the palette
  END FUNCTION GetColorPaletteScript
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 runScript
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Runs the raw gnuplot lines stored in `obj%opts%scripts`
!
! This routine writes the stored script lines to the script file and
! runs gnuplot on it.
!
! 1. It opens the script file.
! 2. It writes the plot setup.
! 3. It writes each line of `obj%opts%scripts`, in order.
! 4. It finishes the script and runs gnuplot.
!
! Set the lines first with `SetScripts`.
!
! See also: [[GnuPlot_:SetScripts]]

INTERFACE
  MODULE SUBROUTINE obj_RunScript(obj)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
  END SUBROUTINE obj_RunScript
END INTERFACE

!----------------------------------------------------------------------------
!                                                              animationStart
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Starts an animation
!
! This routine starts an animation and opens the script file.
! Each plot call after it adds one frame.
! Call [[GnuPlot_:animationShow]] after the last frame.
!
! @note
! Animation does not work with multiplot. The routine raises an error if
! multiplot is on.
! @endnote
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/AnimationStart_test_1.F90)
!
! See also: [[GnuPlot_:animationShow]]

INTERFACE
  MODULE SUBROUTINE obj_animationStart(obj, pauseSeconds)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), OPTIONAL, INTENT(IN) :: pauseSeconds
    !! Pause after each frame, in seconds.
    !! Default is `pauseSeconds` of `DefaultGnuplotOpt_`.
  END SUBROUTINE obj_animationStart
END INTERFACE

!----------------------------------------------------------------------------
!                                                             animationShow
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-09-22
! summary: Ends the animation and shows it
!
! This routine resets the animation flags and the frame index.
! It then finishes the script, closes the file and runs gnuplot.
!
! Call it after the last frame of an animation.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/AnimationStart_test_1.F90)
!
! See also: [[GnuPlot_:animationStart]]

INTERFACE
  MODULE SUBROUTINE obj_animationShow(obj)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
  END SUBROUTINE obj_animationShow
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-23
! summary: Reads the plot settings from a TOML table
!
! This routine reads the settings from `table` into `obj%opts`.
! The keys are the ones of [[GnuPlotOpt_:ImportFromToml]].
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/ImportFromToml_test_1.F90)
!   uses the table-name form, which calls this routine
!
! See also: [[GnuPlot_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds the settings
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-23
! summary: Reads the plot settings from a named table of a TOML file
!
! This routine reads a TOML file, finds the table called `tomlName`,
! and reads the settings from it as [[GnuPlot_:ImportFromToml1]] does.
! Give the file with `afile` or `filename`.
!
! In a debug build, the routine raises an error if it cannot find the
! table.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/ImportFromToml_test_1.F90)
!   reads `GnuPlot_test.toml`
!
! See also: [[GnuPlot_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the TOML table that holds the settings
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Open TOML file to read from
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the TOML file to read from
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, a debug build prints the table. Default is `.FALSE.`.
    !! A release build ignores it.
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_filename@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary: Sets the name of the gnuplot script file
!
! This routine stores `name` as the script file name. The script file
! is `name` plus the extension `.plt`. You can run it later with
! gnuplot to draw the plot again. The default name is `gnuplot_script`.
!
! @note
! Give the name without the `.plt` extension.
! @endnote
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetFilename_test_1.F90)
!
! See also: [[GnuPlot_:SetCommandLine]], [[GnuPlot_:Reset]]

INTERFACE
  MODULE SUBROUTINE obj_SetFilename(obj, name)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: name
    !! Name of the script file, without `.plt`
  END SUBROUTINE obj_SetFilename
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-05-22
! summary: Sets the file that gnuplot writes the picture to
!
! This routine stores `name` as the output file. The script then holds a
! `set output` line for it. If you give no name, the script has no
! such line. Use it with a file terminal such as `"pngcairo"`.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetFilename_test_1.F90)
!
! See also: [[GnuPlot_:SetTerm]]

INTERFACE
  MODULE SUBROUTINE obj_SetOutput(obj, name)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: name
    !! Name of the output file, for example `"plot.png"`
  END SUBROUTINE obj_SetOutput
END INTERFACE

!----------------------------------------------------------------------------
!                                                        setCommand
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-06-23
! summary: Sets the shell command that runs the script file
!
! This routine stores `chars` as the command. After each plot, the
! command runs with the script file name added to its end.
!
! If `chars` is empty or blank, the routine switches the run off. Then the
! script file stays on disk but gnuplot does not start.
! Otherwise, the routine switches the run on.
! The default command is `gnuplot --persist`.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetFilename_test_1.F90)
!
! See also: [[GnuPlot_:SetFilename]], [[GnuPlot_:Reset]]

INTERFACE
  MODULE SUBROUTINE obj_SetCommandLine(obj, chars)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: chars
    !! The command, for example `"gnuplot -p"`; empty runs nothing
  END SUBROUTINE obj_SetCommandLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_options@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary: Stores gnuplot option lines, given as one string
!
! This routine splits `optionStr` at each `;` into gnuplot commands,
! for example `"set grid;set key left"`. Every plot method writes these
! commands to the script before it plots.
!
! If `reset` is `.TRUE.`, the new options replace the stored options.
! This is the default. If `reset` is `.FALSE.`, the new options go after
! the stored options. An empty `optionStr` changes nothing.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetOptions_test_1.F90)
!
! See also: [[GnuPlot_:SetScripts]]

INTERFACE
  MODULE SUBROUTINE obj_SetOptions(obj, optionStr, reset)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    TYPE(String), INTENT(IN) :: optionStr
    !! Gnuplot commands separated by `;`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: reset
    !! `.TRUE.` replaces the stored options, `.FALSE.` appends; default
    !! `.TRUE.`
  END SUBROUTINE obj_SetOptions
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_options@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Stores raw gnuplot lines, given as one string
!
! This routine splits `scriptStr` at each `;` into lines.
! A plain plot method does not write these lines.
! The routine that runs the scripts writes them, in order.
!
! If `reset` is `.TRUE.`, the new lines replace the stored lines.
! If `reset` is `.FALSE.`, the new lines go after the stored lines.
! If `reset` is absent, it is `.TRUE.`.
! An empty `scriptStr` changes nothing.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetOptions_test_1.F90)
!
! See also: [[GnuPlot_:SetOptions]]

INTERFACE
  MODULE SUBROUTINE obj_SetScripts(obj, scriptStr, reset)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    TYPE(String), INTENT(IN) :: scriptStr
    !! Gnuplot lines separated by `;`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: reset
    !! `.TRUE.` replaces the stored lines, `.FALSE.` appends
    !! Default is `.TRUE.`
  END SUBROUTINE obj_SetScripts
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetTerm@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Sets the gnuplot terminal, its size and its font
!
! This routine turns the default terminal off and stores your terminal.
! An argument you leave out takes its default value. It does not keep
! the value of an earlier call.
!
! The defaults are `"wxt"` for `termType`, `[640, 480]` for `termSize`,
! `"Times New Roman"` for `termFont` and `10` for `termFontSize`.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetFilename_test_1.F90)
!
! See also: [[GnuPlot_:SetOutput]], [[GnuPlot_:Reset]]

INTERFACE
  MODULE SUBROUTINE obj_SetTerm(obj, termType, termSize, &
                                termFont, termFontSize)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), OPTIONAL, INTENT(IN) :: termType
    !! Terminal type, for example `"pngcairo"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: termSize(2)
    !! Width and height of the terminal
    CHARACTER(*), OPTIONAL, INTENT(IN) :: termFont
    !! Name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: termFontSize
    !! Size of the font
  END SUBROUTINE obj_SetTerm
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_xlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary: Sets the limits of the x axis
!
! This routine sets the x range to `[lims(1), lims(2)]`.
! The next plot uses this range.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetXLim(obj, lims)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! The lower and upper limits, `[xmin, xmax]`
  END SUBROUTINE obj_SetXLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_ylim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Sets the limits of the x2 axis
!
! This routine sets the range of the x2 axis to `[lims(1), lims(2)]`.
! The x2 axis is the second x axis, drawn at the top by default.
! The next plot uses this range.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLim]], [[GnuPlot_:SetXLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetX2Lim(obj, lims)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! The lower and upper limits, `[x2min, x2max]`
  END SUBROUTINE obj_SetX2Lim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_ylim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary: Sets the limits of the y axis
!
! This routine sets the range of the y axis to `[lims(1), lims(2)]`.
! The next plot uses this range.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLim]], [[GnuPlot_:SetXLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetYLim(obj, lims)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! The lower and upper limits, `[ymin, ymax]`
  END SUBROUTINE obj_SetYLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_ylim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Sets the limits of the y2 axis
!
! This routine sets the range of the y2 axis to `[lims(1), lims(2)]`.
! The y2 axis is the second y axis, drawn on the right by default.
! The next plot uses this range.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLim]], [[GnuPlot_:SetYLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetY2Lim(obj, lims)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! The lower and upper limits, `[y2min, y2max]`
  END SUBROUTINE obj_SetY2Lim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_zlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary: Sets the limits of the z axis
!
! This routine sets the range of the z axis to `[lims(1), lims(2)]`.
! The next 3D plot uses this range.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLim]], [[GnuPlot_:SetXLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetZLim(obj, lims)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! The lower and upper limits, `[zmin, zmax]`
  END SUBROUTINE obj_SetZLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_zlim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-31
! summary: Sets the limits of the colorbar
!
! This routine sets the range of the colorbar to `[lims(1), lims(2)]`.
! The next plot uses this range to map values to colours.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLim]], [[GnuPlot_:SetXLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetCBLim(obj, lims)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! The lower and upper limits, `[cbmin, cbmax]`
  END SUBROUTINE obj_SetCBLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                       set_axis@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Sets the limits of the axis given by `direction`
!
! This routine sets the range `[lims(1), lims(2)]` of one axis.
! The `direction` can be `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"`
! (the colorbar).
! The case does not matter.
! For any other value, the routine sets nothing. In debug mode, it also
! raises a warning.
!
! Changes:
!   - 2026-12-17: `direction` is required (it was optional)
!
! Examples
!
! - [test 2](|classes|GnuPlot/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlot_:SetXLim]], [[GnuPlot_:SetX2Lim]],
! [[GnuPlot_:SetYLim]], [[GnuPlot_:SetY2Lim]], [[GnuPlot_:SetZLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetAxisLim(obj, lims, direction)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! The lower and upper limits of the axis
    CHARACTER(*), INTENT(IN) :: direction
    !! The axis: `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"`
  END SUBROUTINE obj_SetAxisLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_zlim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Sets the scale of the axis given by `direction`
!
! This routine sets the scale of one axis.
! The `direction` can be `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"`
! (the colorbar).
! The case does not matter.
! For any other value, the routine sets nothing. In debug mode, it also
! raises a warning.
! The values of `scaleChar` and `logBase` have the same meaning as in
! [[GnuPlot_:SetXScale]].
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXScale_test_1.F90)
!
! See also: [[GnuPlot_:SetXScale]], [[GnuPlot_:SetX2Scale]],
! [[GnuPlot_:SetYScale]], [[GnuPlot_:SetY2Scale]]

INTERFACE
  MODULE SUBROUTINE obj_SetPlotScale(obj, scaleChar, direction, logBase)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! Scale type: `"auto"`, `"a"`, `"log"` or `"l"`
    CHARACTER(*), INTENT(IN) :: direction
    !! The axis: `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! Base of the logarithm for a log scale; default 10
  END SUBROUTINE obj_SetPlotScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetXScale@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Sets the scale of the x axis
!
! This routine sets the scale of the x axis.
! If `scaleChar` is `"auto"` or `"a"`, gnuplot chooses the axis range
! (`set autoscale x`).
! If it is `"log"` or `"l"`, the axis gets a logarithmic scale.
! The case does not matter. Any other value selects a linear scale.
!
! For a logarithmic scale, `logBase` is the base of the logarithm.
! Its default is 10.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXScale_test_1.F90)
!
! See also: [[GnuPlot_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetXScale(obj, scaleChar, logBase)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! Scale type: `"auto"`, `"a"`, `"log"` or `"l"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! Base of the logarithm for a log scale; default 10
  END SUBROUTINE obj_SetXScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetX2Scale@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Sets the scale of the x2 axis
!
! This routine sets the scale of the x2 axis.
! The values of `scaleChar` and `logBase` have the same meaning as in
! [[GnuPlot_:SetXScale]].
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXScale_test_1.F90)
!
! See also: [[GnuPlot_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetX2Scale(obj, scaleChar, logBase)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! Scale type: `"auto"`, `"a"`, `"log"` or `"l"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! Base of the logarithm for a log scale; default 10
  END SUBROUTINE obj_SetX2Scale
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetYScale@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Sets the scale of the y axis
!
! This routine sets the scale of the y axis.
! The values of `scaleChar` and `logBase` have the same meaning as in
! [[GnuPlot_:SetXScale]].
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXScale_test_1.F90)
!
! See also: [[GnuPlot_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetYScale(obj, scaleChar, logBase)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! Scale type: `"auto"`, `"a"`, `"log"` or `"l"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! Base of the logarithm for a log scale; default 10
  END SUBROUTINE obj_SetYScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetY2Scale@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Sets the scale of the y2 axis
!
! This routine sets the scale of the y2 axis.
! The values of `scaleChar` and `logBase` have the same meaning as in
! [[GnuPlot_:SetXScale]].
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXScale_test_1.F90)
!
! See also: [[GnuPlot_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetY2Scale(obj, scaleChar, logBase)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! Scale type: `"auto"`, `"a"`, `"log"` or `"l"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! Base of the logarithm for a log scale; default 10
  END SUBROUTINE obj_SetY2Scale
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetZScale@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Sets the scale of the z axis
!
! This routine sets the scale of the z axis.
! The values of `scaleChar` and `logBase` have the same meaning as in
! [[GnuPlot_:SetXScale]].
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXScale_test_1.F90)
!
! See also: [[GnuPlot_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetZScale(obj, scaleChar, logBase)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! Scale type: `"auto"`, `"a"`, `"log"` or `"l"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! Base of the logarithm for a log scale; default 10
  END SUBROUTINE obj_SetZScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetCBScale@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Sets the scale of the colorbar axis
!
! This routine sets the scale of the colorbar axis.
! The values of `scaleChar` and `logBase` have the same meaning as in
! [[GnuPlot_:SetXScale]].
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetXScale_test_1.F90)
!
! See also: [[GnuPlot_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetCBScale(obj, scaleChar, logBase)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! Scale type: `"auto"`, `"a"`, `"log"` or `"l"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! Base of the logarithm for a log scale; default 10
  END SUBROUTINE obj_SetCBScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_plottitle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-23
! summary: Sets the plot title
!
! This routine sets the text of the plot title.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `title` is empty, the routine does nothing.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetTitle(obj, title, color, fontSize, fontName, &
                                 rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: title
    !! The text of the title
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetTitle
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_xlabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-23
! summary: Sets the label of the x axis
!
! This routine sets the text of the x axis label.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `label` is empty, the routine does nothing.
!
! Changes:
!   - 2025-12-22: Updated by Shion Shimizu
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetXLabel(obj, label, color, fontSize, fontName, &
                                  rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: label
    !! The text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetXLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_x2label@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-23
! summary: Sets the label of the x2 axis
!
! This routine sets the text of the x2 axis label.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `label` is empty, the routine does nothing.
!
! Changes:
!   - 2025-12-22: Updated by Shion Shimizu
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetX2Label(obj, label, color, fontSize, fontName, &
                                   rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: label
    !! The text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetX2Label
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_ylabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-23
! summary: Sets the label of the y axis
!
! This routine sets the text of the y axis label.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `label` is empty, the routine does nothing.
!
! Changes:
!   - 2025-12-22: Updated by Shion Shimizu
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetYLabel(obj, label, color, fontSize, fontName, &
                                  rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: label
    !! The text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetYLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_y2label@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-23
! summary: Sets the label of the y2 axis
!
! This routine sets the text of the y2 axis label.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `label` is empty, the routine does nothing.
!
! Changes:
!   - 2025-12-22: Updated by Shion Shimizu
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetY2Label(obj, label, color, fontSize, fontName, &
                                   rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: label
    !! The text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetY2Label
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_zblabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-23
! summary: Sets the label of the z axis
!
! This routine sets the text of the z axis label.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `label` is empty, the routine does nothing.
!
! Changes:
!   - 2025-12-22: Updated by Shion Shimizu
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetZLabel(obj, label, color, fontSize, fontName, &
                                  rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: label
    !! The text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetZLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_cblabel@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-31
! summary: Sets the label of the colorbar
!
! This routine sets the text of the colorbar label.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `label` is empty, the routine does nothing.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetCBLabel(obj, label, color, fontSize, fontName, &
                                   rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: label
    !! The text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetCBLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                       set_label@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-23
! summary: Sets the label of the axis chosen by `direction`
!
! This routine sets the text of one axis label.
! It can also set the color, font name, font size and rotation.
! An option that you leave out keeps its current value.
! If `label` is empty, the routine does nothing.
! If `direction` is not one of the listed values, it does nothing. In
! debug mode, it also raises a warning.
!
! Changes:
!   - 2025-12-22: Updated by Shion Shimizu
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetTitle_test_1.F90)
!
! See also: [[GnuPlot_:SetXLabel]], [[GnuPlot_:SetX2Label]],
! [[GnuPlot_:SetYLabel]], [[GnuPlot_:SetY2Label]], [[GnuPlot_:SetZLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetAxisLabel(obj, direction, label, color, &
                                     fontSize, fontName, rotate)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: direction
    !! Axis: `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"` (the colorbar).
    !! Case does not matter.
    CHARACTER(*), INTENT(IN) :: label
    !! The text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! Text color; if absent, the label keeps its current color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! Font name; if absent, the label keeps its current font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! Font size; if absent, the label keeps its current size
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! Rotation angle in degrees; if absent, the angle does not change
  END SUBROUTINE obj_SetAxisLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                             reset_to_defaults@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Resets all plot settings to their default values
!
! This routine resets every setting in `obj%opts`:
!
! 1. It selects the default terminal and clears the output name.
! 2. It selects the figure preset `"default"` and switches the old
!    default style on, for the preset `"none"`.
! 3. It sets the script file name to `gnuplot_script`.
! 4. It sets the command line to `gnuplot --persist`. Gnuplot runs
!    after the script file is complete.
! 5. It deletes the stored options and scripts.
! 6. It removes the title, and the label, scale and limits of each axis.
! 7. It resets the options of line, surface and contour plots.
! 8. It clears the pause time, and switches multiplot and animation off.
!
! Changes:
!   - 2026-12-17: resets all settings (it kept the output, title, axes
!     and options of surface and contour plots)
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetFilename_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/Reset_test_1.F90)
!   with a new plot after `Reset`
!
! See also: [[GnuPlot_:SetFilename]], [[GnuPlot_:SetCommandLine]]

INTERFACE
  MODULE SUBROUTINE obj_Reset(obj)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object to reset
  END SUBROUTINE obj_Reset
END INTERFACE

!----------------------------------------------------------------------------
!                                         use_preset_configuration@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Switches the default plot preset on or off
!
! This setting has an effect only with the figure preset `"none"`; see
! [[GnuPlot_:SetPreset]]. When it is on, the script starts with the old
! default gnuplot settings of this class. When it is off, the script holds
! your own settings alone. It is on by default.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetFilename_test_1.F90)
!
! See also: [[GnuPlot_:Reset]]

INTERFACE
  MODULE SUBROUTINE obj_SetUseDefaultPreset(obj, abool)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    LOGICAL(LGT), INTENT(IN) :: abool
    !! `.TRUE.` writes the default preset, `.FALSE.` does not
  END SUBROUTINE obj_SetUseDefaultPreset
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetPreset@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Selects a figure preset for a paper
!
! A preset sets the size, the gaps, the fonts, the ticks, the grid, the
! legend and the curve styles. The program sets the number of panels with
! [[GnuPlot_:multiplot]].
!
! The names are `"paper_graph_1"`, `"paper_graph_2"` and
! `"paper_graph_3"`. The figures are 9, 14 and 19 cm wide.
!
! A new object has the preset `"default"`. It has the values of
! `"paper_graph_1"`, and [[GnuPlot_:contour]] outside a multiplot draws
! with the values of `"paper_cmap_1"`. In a multiplot, select a
! `"paper_cmap"` preset for colour maps. The name `"none"` switches the
! presets off; the plot then looks as before the presets.
!
! `"paper_cmap_1"`, `"paper_cmap_2"` and `"paper_cmap_3"` have the same
! widths. They are for colour maps with [[GnuPlot_:contour]]: a colour
! bar in each panel, no grid and no legend. The palette is `"lapaz"`; the
! others are in [[GetColorPaletteScript]]. Change it with
! `obj%opts%splotOpts%paletteName`, or with the toml key
! `splotOpts.paletteName`. Set the limits of the colour bar with
! `SetCBLim`.
! `surf` and `plot3d` do not use these presets.
!
! The values are in `obj%opts%style`. You can change them after this
! call, for example `obj%opts%style%panelHeight = 2.5_DFP`.
!
! @note
! If you use the second y axis, set its label or its limits. The right
! side then shows the ticks of that axis. The same holds for the second
! x axis.
! @endnote
!
! Changes:
!   - 2026-12-23: Added the presets for colour maps
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetPreset_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/SetPreset_test_2.F90)
!   with the colour map presets
!
! See also: [[GnuPlotOpt_:SetPreset]], [[GnuPlotStyle_]]

INTERFACE
  MODULE SUBROUTINE obj_SetPreset(obj, name)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: name
    !! Name of the preset
  END SUBROUTINE obj_SetPreset
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetPanelLabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Sets the text after the letter in the label of the next panel
!
! With a figure preset, each panel of a multiplot has a label with a
! letter, such as (a). This routine adds `text` after the letter.
!
! The text is for the next panel only. Call the routine before each plot
! that needs a text.
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetPreset_test_1.F90)
!
! See also: [[GnuPlot_:multiplot]], [[GnuPlot_:SetPreset]]

INTERFACE
  MODULE SUBROUTINE obj_SetPanelLabel(obj, text)
    CLASS(GnuPlot_), INTENT(INOUT) :: obj
    !! The `GnuPlot_` object
    CHARACTER(*), INTENT(IN) :: text
    !! Text of the panel, for example `"z = 10 m"`
  END SUBROUTINE obj_SetPanelLabel
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GnuPlot_Class
