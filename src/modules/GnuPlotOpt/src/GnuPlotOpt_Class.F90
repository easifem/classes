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

MODULE GnuPlotOpt_Class

USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE
PRIVATE

PUBLIC :: GnuPlotOpt_
PUBLIC :: DefaultGnuplotOpt_
PUBLIC :: GnuPlotLabel_
PUBLIC :: GnuPlotAxis_
PUBLIC :: GnuPlotTick_
PUBLIC :: GnuPlotPlotOpts_
PUBLIC :: GnuPlotStyle_
PUBLIC :: GNUPLOT_MAX_CURVE_STYLES

INTEGER(I4B), PARAMETER :: NOT_INITIALIZED = -32000

INTEGER(I4B), PARAMETER :: GNUPLOT_MAX_CURVE_STYLES = 5
!! Number of curve styles in `GnuPlotStyle_`

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE DefaultGnuplotOpt_
  CHARACTER(4) :: termType = 'wxt'
  CHARACTER(15) :: termFont = 'Times New Roman'
  CHARACTER(5) :: paletteName = "lapaz"
  INTEGER(I4B) :: termFontSize = 10
  INTEGER(I4B) :: numLevels = 10
  INTEGER(I4B) :: maxNumberPlots = 20
  !! Smallest size of `plotCommand` in `GnuPlot_`, not a limit
  INTEGER(I4B) :: termSize(2) = [640, 480]
  CHARACTER(18) :: filename = "gnuplot_script"
  CHARACTER(11) :: dataStyle = "linespoints"
  CHARACTER(45) :: commentLine = &
                   '# -------------------------------------------'
  CHARACTER(17) :: commandLine = "gnuplot --persist"
  REAL(DFP) :: pauseSeconds = 2.0_DFP
  LOGICAL(LGT) :: fill = .FALSE.
  CHARACTER(15) :: styleFont = "Times New Roman"
  !! Font of the figure presets
  CHARACTER(9) :: legendPosition = "top right"
  !! Legend position of the figure presets
  CHARACTER(8) :: panelLabelPosition = "top left"
  !! Corner of the panel labels of the figure presets
END TYPE DefaultGnuplotOpt_

TYPE(DefaultGnuplotOpt_), PARAMETER :: defaultOpt = DefaultGnuplotOpt_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Label_ for title and axis labels

TYPE :: GnuPlotLabel_
  LOGICAL(LGT) :: isConfigured = .FALSE.
  CHARACTER(:), ALLOCATABLE :: text
  CHARACTER(:), ALLOCATABLE :: color
  CHARACTER(:), ALLOCATABLE :: fontname
  INTEGER(I4B) :: fontsize = NOT_INITIALIZED
  INTEGER(I4B) :: rotate = NOT_INITIALIZED
END TYPE GnuPlotLabel_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Tick_ for axis ticks

TYPE :: GnuPlotTick_
  LOGICAL(LGT) :: isConfigured = .FALSE.
  INTEGER(I4B) :: plotscale = 0
  INTEGER(I4B) :: logBase = 10
  LOGICAL(LGT) :: hasLims = .FALSE.
  !! `.TRUE.` when `lims` holds a range, `.FALSE.` when it is undefined
  REAL(DFP) :: lims(2)
END TYPE GnuPlotTick_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Axis_ type consist of label and tick

TYPE :: GnuPlotAxis_
  TYPE(String) :: name
  TYPE(GnuPlotLabel_) :: label
  TYPE(GnuPlotTick_) :: tick
END TYPE GnuPlotAxis_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-31
! summary:  options for plotting (plot, contour etc)

TYPE :: GnuPlotPlotOpts_
  TYPE(String), ALLOCATABLE :: lspecs(:)
  TYPE(String) :: dataStyle
  ! datastyle: lines, points, linespoints
  LOGICAL(LGT) :: scaleData = .FALSE.
  TYPE(String) :: dataScale(3)
END TYPE GnuPlotPlotOpts_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-05-21
! summary:  Splot (Contour, surf) options

TYPE :: GnuPlotSplotOpts_
  TYPE(String), ALLOCATABLE :: lspecs(:)
  LOGICAL(LGT) :: fill = .FALSE.
  INTEGER(I4B) :: numLevels = 10
  LOGICAL(LGT) :: discreteLevel = .FALSE.
  REAL(DFP), ALLOCATABLE :: levels(:)
  TYPE(String) :: paletteName
END TYPE GnuPlotSplotOpts_

!----------------------------------------------------------------------------
!                                                              GnuPlotStyle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Look of a figure for papers, filled by a preset
!
! A preset sets all components of this type. See
! [[GnuPlotOpt_:SetPreset]]. You can change a component afterwards.
!
! Without a call to `SetPreset`, the style is the preset `"default"`.
! It has the values of `"paper_graph_1"`, and `contour` draws with the
! values of `"paper_cmap_1"`. The texts of the style (font, legend and
! panel label positions) are empty until a preset or the plot fills them.
!
! The style does not set the number of panels. The program does that with
! [[GnuPlot_:multiplot]].
!
! Lengths are in cm. Font sizes and line widths are in points.

TYPE :: GnuPlotStyle_
  LOGICAL(LGT) :: isActive = .TRUE.
  !! If false, the plot does not use this style (preset `"none"`)
  LOGICAL(LGT) :: isAuto = .TRUE.
  !! If true, the style is the preset `"default"`: `contour` outside a
  !! multiplot draws a colour map, other plots use the graph style
  TYPE(String) :: name
  !! Name of the preset, for example `"paper_graph_1"`
  LOGICAL(LGT) :: isColorMap = .FALSE.
  !! If true, `contour` draws a colour map with a colour bar.
  !! The presets `"paper_cmap_1"` to `"paper_cmap_3"` set it.

  REAL(DFP) :: width = 9.0_DFP
  !! Width of the figure
  REAL(DFP) :: panelHeight = 5.0_DFP
  !! Height of the plot box of one panel, without labels
  REAL(DFP) :: rowGap = 0.5_DFP
  !! Gap between two rows that share the x axis.
  !! Rows with separate x axes get more space, for the labels.
  REAL(DFP) :: colGap = 0.6_DFP
  !! Gap between two columns that share the y axis.
  !! Columns with separate y axes get more space, for the labels.
  REAL(DFP) :: leftMargin = 1.5_DFP
  !! Space for the y label and tick labels.
  !! Only a multiplot and a colour map use it.

  TYPE(String) :: fontName
  !! Font of all texts
  INTEGER(I4B) :: axisLabelSize = 10
  !! Font size of the axis labels
  INTEGER(I4B) :: tickLabelSize = 8
  !! Font size of the tick labels and of the title
  INTEGER(I4B) :: legendSize = 8
  !! Font size of the legend
  INTEGER(I4B) :: panelLabelSize = 8
  !! Font size of the panel labels, such as (a). They are bold.

  LOGICAL(LGT) :: majorGrid = .TRUE.
  !! Draw dotted grid lines at the major ticks
  LOGICAL(LGT) :: minorGrid = .TRUE.
  !! Draw dotted grid lines at the minor ticks
  LOGICAL(LGT) :: minorTicks = .TRUE.
  !! Draw minor ticks
  LOGICAL(LGT) :: mirrorTicks = .TRUE.
  !! Draw ticks also on the top and on the right side

  TYPE(String) :: legendPosition
  !! Position of the legend, for example `"top right"`
  TYPE(String) :: panelLabelPosition
  !! Corner of the panel label: `"top left"`, `"top right"`,
  !! `"bottom left"` or `"bottom right"`

  REAL(DFP) :: curveWidth(GNUPLOT_MAX_CURVE_STYLES) = 1.0_DFP
  !! Line width of each curve
  CHARACTER(7) :: curveColor(GNUPLOT_MAX_CURVE_STYLES) = &
                  ["#0072B2", "#D55E00", "#009E73", "#000000", "#CC79A7"]
  !! Colour of each curve
  INTEGER(I4B) :: curveDash(GNUPLOT_MAX_CURVE_STYLES) = [1, 2, 4, 3, 5]
  !! Gnuplot dash type of each curve
  TYPE(String) :: curveTitle(GNUPLOT_MAX_CURVE_STYLES)
  !! Legend text of each curve. If empty, the program gives the text.

  LOGICAL(LGT) :: shareX = .FALSE.
  !! The rows of a multiplot share the x axis. `multiplot` sets it.
  LOGICAL(LGT) :: shareY = .FALSE.
  !! The columns of a multiplot share the y axis. `multiplot` sets it.
  TYPE(String) :: panelText
  !! Text after the letter in the label of the next panel
END TYPE GnuPlotStyle_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Gnuplot Default Options

TYPE :: GnuplotOpt_

  TYPE(GnuPlotPlotOpts_) :: plotOpts

  TYPE(GnuPlotSplotOpts_) :: splotOpts

  TYPE(GnuPlotStyle_) :: style
  !! Look of the figure. A preset fills it.

  LOGICAL(LGT) :: isInitiated = .FALSE.

  LOGICAL(LGT) :: runAfterWrite = .TRUE.

  LOGICAL(LGT) :: pauseAfterDraw = .FALSE.

  TYPE(GnuPlotLabel_) :: title
  TYPE(GnuPlotAxis_) :: xaxis, yaxis, zaxis, x2axis, y2axis, &
                        cbAxis

  TYPE(String) :: filename
  ! the name of physical file to write the gnuplot script
  TYPE(String) :: output
  ! the name of output used for pngcairo etc.
  TYPE(String) :: commandline

  TYPE(String), ALLOCATABLE :: options(:)
  ! vector of strings for gnuplot options
  TYPE(String), ALLOCATABLE :: scripts(:)
  ! vector of strings for gnuplot scripts

  ! terminal
  LOGICAL(LGT) :: useDefaultTerm = .TRUE.
  TYPE(String) :: termType, termFont
  ! termtype: wxt, qt, pngcairo, svg etc
  ! termfont: Times New Roman etc
  INTEGER(I4B) :: termFontSize
  INTEGER(I4B) :: termSize(2)

  ! animation
  LOGICAL(LGT) :: showAnimation = .FALSE.
  INTEGER(I4B) :: frameIndex
  REAL(DFP) :: pauseSeconds = 0.0_DFP

  ! multiplot parameters
  LOGICAL(LGT) :: setMultiplot = .FALSE.
  INTEGER(I4B) :: multiplotDims(2)  ! row and col
  INTEGER :: multiplotIndex

  ! TODO: separate some configs
  LOGICAL(LGT) :: useDefaultPreset = .TRUE.

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate

  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate

  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  FINAL :: obj_Finalize

  !! @SET methods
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

  ! @TomlMethods
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1

  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2

  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2

END TYPE GnuplotOpt_

!----------------------------------------------------------------------------
!                                             Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-06
! summary:  Initialize the options object.
!
! It first calls `DEALLOCATE`, which removes all options already set.
! Then it sets the default file name and command line, and
! `obj%isInitiated` becomes `.TRUE.`.
!
! Changes:
!   - 2025-02-21
!   - 2026-12-17: sets the defaults (it did nothing)
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-06-06
! summary: Deallocate the options object.
!
! It frees all memory of `obj` and returns every component to its
! default state. The file name, output and command line become empty.
! `obj%isInitiated` becomes `.FALSE.`.
!
! Changes:
!   - 2025-02-21
!   - 2026-12-17: resets the object (it did nothing)
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Finalize@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2025-05-07
! summary:  Finalizer of the options object.
!
! The compiler calls this routine when it destroys a `GnuPlotOpt_`
! object. It calls `DEALLOCATE`, which does not run gnuplot.

INTERFACE
  MODULE SUBROUTINE obj_Finalize(obj)
    TYPE(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
  END SUBROUTINE obj_Finalize
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Display@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-06-06
! summary: Display the options object.
!
! Writes `msg` and the title `GnuPlotOpt_Class` to the unit `unitno`,
! then the main settings of `obj`:
!
! - the file name, output, command line and run flags,
! - the terminal, if you called `SetTerm`,
! - `options` and `scripts`, if any,
! - the title, and the label, scale and limits of each axis that you
!   configured.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/Display_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(GnuPlotOpt_), INTENT(IN) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: msg
    !! the message to write
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_filename@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary:  Set the name of the gnuplot script file.
!
! Stores `name` in `obj%filename`. The routine that plots writes its
! commands to this file. Gnuplot can run it later to reproduce the plot.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetFilename_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetOutput]]

INTERFACE
  MODULE SUBROUTINE obj_SetFilename(obj, name)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the script file
  END SUBROUTINE obj_SetFilename
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_filename@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-05-22
! summary:  Set the name of the output file.
!
! Stores `name` in `obj%output`. Terminals such as `pngcairo` write
! the plot to this file.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetOutput_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetFilename]]

INTERFACE
  MODULE SUBROUTINE obj_SetOutput(obj, name)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the output file
  END SUBROUTINE obj_SetOutput
END INTERFACE

!----------------------------------------------------------------------------
!                                                        setCommand
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-06-23
! summary:  Set the shell command that runs after the script is written.
!
! Stores `chars` in `obj%commandline` and sets `obj%runAfterWrite`
! to `.TRUE.`.
!
! If `chars` is empty or blank, it clears the command and sets
! `obj%runAfterWrite` to `.FALSE.`. Then no command runs.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetCommandLine_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/SetCommandLine_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetCommandLine(obj, chars)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: chars
    !! the command to run; empty or blank means run nothing
  END SUBROUTINE obj_SetCommandLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_options@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary:  Set the gnuplot options from one string.
!
! Splits `optionStr` at each semicolon and stores the pieces in
! `obj%options`. Each piece is one gnuplot option command.
!
! By default, the new pieces replace the old options.
! If `reset` is false, the new pieces follow the old options.
! If `index` is present, piece `ii` overwrites `obj%options(index(ii))`.
! Then `reset` has no effect and counts as false.
! The options array grows when `MAXVAL(index)` exceeds its size.
! If `optionStr` is empty, nothing changes.
!
! With `index`, the old options may be empty. New entries that no piece
! fills are empty.
! `SIZE(index)` must be at least the number of pieces in `optionStr`.
! Otherwise a debug build raises an error, and the routine ignores the
! pieces that have no index.
!
! Changes:
!   - 2026-05-05: Added `index` to overwrite single options
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetOptions_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/SetOptions_test_2.F90)
!
! See also: [[GnuPlotOpt_:SetScripts]]

INTERFACE
  MODULE SUBROUTINE obj_SetOptions(obj, optionStr, reset, index)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    TYPE(String), INTENT(IN) :: optionStr
    !! gnuplot options, separated by semicolons
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: reset
    !! true replaces the old options, false appends; default true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: INDEX(:)
    !! positions in `obj%options` to overwrite
  END SUBROUTINE obj_SetOptions
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_options@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Set the gnuplot scripts from one string.
!
! Splits `scriptStr` at each semicolon and stores the pieces in
! `obj%scripts`.
!
! If `reset` is true, the new pieces replace the old scripts.
! If `reset` is false, the new pieces follow the old scripts.
! If `reset` is absent, it is true, as in `SetOptions`.
! If `scriptStr` is empty, nothing changes.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetScripts_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/SetScripts_test_2.F90)
!
! See also: [[GnuPlotOpt_:SetOptions]]

INTERFACE
  MODULE SUBROUTINE obj_SetScripts(obj, scriptStr, reset)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    TYPE(String), INTENT(IN) :: scriptStr
    !! gnuplot commands, separated by semicolons
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: reset
    !! true replaces the old scripts, false appends to them
    !! default is true
  END SUBROUTINE obj_SetScripts
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetTerm@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Set the gnuplot terminal.
!
! Sets the terminal type, size, font and font size.
! An absent argument gets its default value.
! The defaults are `"wxt"`, `[640, 480]`, `"Times New Roman"` and 10.
!
! The call also sets `obj%useDefaultTerm` to `.FALSE.`.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetTerm_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetTerm(obj, termType, termSize, &
                                termFont, termFontSize)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), OPTIONAL, INTENT(IN) :: termType
    !! terminal type, for example `"wxt"` or `"pngcairo"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: termSize(2)
    !! width and height of the terminal
    CHARACTER(*), OPTIONAL, INTENT(IN) :: termFont
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: termFontSize
    !! size of the font
  END SUBROUTINE obj_SetTerm
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_xlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the limits of the x axis.
!
! Sets the range of the x axis to `[lims(1), lims(2)]`.
! It also marks the x axis as configured and sets `hasLims` of its
! tick to `.TRUE.`.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetXLim_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetXLim(obj, lims)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! lower and upper limit
  END SUBROUTINE obj_SetXLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_ylim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Set the limits of the secondary x axis.
!
! Sets the range of the x2 axis to `[lims(1), lims(2)]`.
! It also marks the x2 axis as configured and sets `hasLims` of its
! tick to `.TRUE.`.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetX2Lim_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetX2Lim(obj, lims)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! lower and upper limit
  END SUBROUTINE obj_SetX2Lim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_ylim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the limits of the y axis.
!
! Sets the range of the y axis to `[lims(1), lims(2)]`.
! It also marks the y axis as configured and sets `hasLims` of its
! tick to `.TRUE.`.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetYLim_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetYLim(obj, lims)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! lower and upper limit
  END SUBROUTINE obj_SetYLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_ylim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Set the limits of the secondary y axis.
!
! Sets the range of the y2 axis to `[lims(1), lims(2)]`.
! It also marks the y2 axis as configured and sets `hasLims` of its
! tick to `.TRUE.`.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetY2Lim_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetY2Lim(obj, lims)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! lower and upper limit
  END SUBROUTINE obj_SetY2Lim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_zlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the limits of the z axis.
!
! Sets the range of the z axis to `[lims(1), lims(2)]`.
! It also marks the z axis as configured and sets `hasLims` of its
! tick to `.TRUE.`.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetZLim_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetZLim(obj, lims)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! lower and upper limit
  END SUBROUTINE obj_SetZLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_zlim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-31
! summary:  Set the limits of the colorbar.
!
! Sets the range of the colorbar to `[lims(1), lims(2)]`.
! It also marks the colorbar axis as configured and sets `hasLims` of
! its tick to `.TRUE.`.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetCBLim_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetCBLim(obj, lims)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! lower and upper limit
  END SUBROUTINE obj_SetCBLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                       set_axis@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Set the limits of the axis named by `direction`.
!
! Sets the range of one axis to `[lims(1), lims(2)]`.
! `direction` picks the axis. Case does not matter.
! The valid values are `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` and `"CB"`
! (the colorbar).
!
! With any other value, it changes nothing. In debug mode, it also
! raises a warning.
!
! Changes:
!   - 2026-12-17: `direction` is required (it was optional)
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetAxisLim_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/SetAxisLim_test_2.F90)
!   for the colorbar
!
! See also: [[GnuPlotOpt_:SetXLim]], [[GnuPlotOpt_:SetYLim]],
! [[GnuPlotOpt_:SetZLim]]

INTERFACE
  MODULE SUBROUTINE obj_SetAxisLim(obj, lims, direction)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    REAL(DFP), INTENT(IN) :: lims(2)
    !! lower and upper limit
    CHARACTER(*), INTENT(IN) :: direction
    !! the axis: `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"`
  END SUBROUTINE obj_SetAxisLim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        set_zlim@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary: Set the scale of the axis named by `direction`.
!
! Sets autoscale or a logarithmic scale on one axis.
! `direction` picks the axis. Case does not matter.
! The valid values are `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` and `"CB"`
! (the colorbar).
!
! `scaleChar` picks the scale. Case does not matter.
!
! - `"AUTO"` or `"A"` turns on autoscale.
! - `"LOG"` or `"L"` gives the logarithmic scale.
!
! With any other `scaleChar`, the axis has no scale.
! With any other `direction`, it changes nothing. In debug mode, it
! also raises a warning.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetPlotScale_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/SetAxisLim_test_2.F90)
!   for the colorbar
!
! See also: [[GnuPlotOpt_:SetXScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetPlotScale(obj, scaleChar, direction, logBase)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! the scale: `"AUTO"`, `"A"`, `"LOG"` or `"L"`
    CHARACTER(*), INTENT(IN) :: direction
    !! the axis: `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! base of the logarithm; default 10; ignored unless the scale is log
  END SUBROUTINE obj_SetPlotScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                      set_xscale@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the x axis.
!
! Sets autoscale or a logarithmic scale on the x axis.
! `scaleChar` picks the scale. Case does not matter.
!
! - `"AUTO"` or `"A"` turns on autoscale.
! - `"LOG"` or `"L"` gives the logarithmic scale.
!
! With any other `scaleChar`, the axis has no scale.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetXScale_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/SetXScale_test_2.F90)
!
! See also: [[GnuPlotOpt_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetXScale(obj, scaleChar, logBase)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! the scale: `"AUTO"`, `"A"`, `"LOG"` or `"L"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! base of the logarithm; default 10; ignored unless the scale is log
  END SUBROUTINE obj_SetXScale
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the secondary x axis.
!
! Sets autoscale or a logarithmic scale on the x2 axis.
! `scaleChar` picks the scale. Case does not matter.
!
! - `"AUTO"` or `"A"` turns on autoscale.
! - `"LOG"` or `"L"` gives the logarithmic scale.
!
! With any other `scaleChar`, the axis has no scale.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetX2Scale_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetX2Scale(obj, scaleChar, logBase)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! the scale: `"AUTO"`, `"A"`, `"LOG"` or `"L"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! base of the logarithm; default 10; ignored unless the scale is log
  END SUBROUTINE obj_SetX2Scale
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the y axis.
!
! Sets autoscale or a logarithmic scale on the y axis.
! `scaleChar` picks the scale. Case does not matter.
!
! - `"AUTO"` or `"A"` turns on autoscale.
! - `"LOG"` or `"L"` gives the logarithmic scale.
!
! With any other `scaleChar`, the axis has no scale.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetYScale_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetYScale(obj, scaleChar, logBase)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! the scale: `"AUTO"`, `"A"`, `"LOG"` or `"L"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! base of the logarithm; default 10; ignored unless the scale is log
  END SUBROUTINE obj_SetYScale
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the secondary y axis.
!
! Sets autoscale or a logarithmic scale on the y2 axis.
! `scaleChar` picks the scale. Case does not matter.
!
! - `"AUTO"` or `"A"` turns on autoscale.
! - `"LOG"` or `"L"` gives the logarithmic scale.
!
! With any other `scaleChar`, the axis has no scale.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetY2Scale_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetY2Scale(obj, scaleChar, logBase)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! the scale: `"AUTO"`, `"A"`, `"LOG"` or `"L"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! base of the logarithm; default 10; ignored unless the scale is log
  END SUBROUTINE obj_SetY2Scale
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the z axis.
!
! Sets autoscale or a logarithmic scale on the z axis.
! `scaleChar` picks the scale. Case does not matter.
!
! - `"AUTO"` or `"A"` turns on autoscale.
! - `"LOG"` or `"L"` gives the logarithmic scale.
!
! With any other `scaleChar`, the axis has no scale.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetZScale_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetZScale(obj, scaleChar, logBase)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! the scale: `"AUTO"`, `"A"`, `"LOG"` or `"L"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! base of the logarithm; default 10; ignored unless the scale is log
  END SUBROUTINE obj_SetZScale
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the scale of the colorbar.
!
! Sets autoscale or a logarithmic scale on the colorbar axis.
! `scaleChar` picks the scale. Case does not matter.
!
! - `"AUTO"` or `"A"` turns on autoscale.
! - `"LOG"` or `"L"` gives the logarithmic scale.
!
! With any other `scaleChar`, the axis has no scale.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetCBScale_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetPlotScale]]

INTERFACE
  MODULE SUBROUTINE obj_SetCBScale(obj, scaleChar, logBase)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: scaleChar
    !! the scale: `"AUTO"`, `"A"`, `"LOG"` or `"L"`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: logBase
    !! base of the logarithm; default 10; ignored unless the scale is log
  END SUBROUTINE obj_SetCBScale
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_plottitle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary:  Set the title of the plot.
!
! Sets the text of the plot title and marks the title as configured.
! The optional arguments change the style of the title.
! A style you leave out keeps its current value.
!
! If `title` is empty, the routine changes nothing.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetTitle_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetTitle(obj, title, color, fontSize, fontName, &
                                 rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: title
    !! text of the title
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetTitle
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_xlabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the label of the x axis.
!
! Sets the text of the x axis label and marks the label as configured.
! The optional arguments change the style of the label.
! A style you leave out keeps its current value.
!
! If `label` is empty, the routine changes nothing.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetXLabel_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetXLabel(obj, label, color, fontSize, fontName, &
                                  rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: label
    !! text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetXLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_x2label@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the label of the secondary x axis.
!
! Sets the text of the x2 axis label and marks the label as configured.
! The optional arguments change the style of the label.
! A style you leave out keeps its current value.
!
! If `label` is empty, the routine changes nothing.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetX2Label_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetX2Label(obj, label, color, fontSize, fontName, &
                                   rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: label
    !! text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetX2Label
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_ylabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the label of the y axis.
!
! Sets the text of the y axis label and marks the label as configured.
! The optional arguments change the style of the label.
! A style you leave out keeps its current value.
!
! If `label` is empty, the routine changes nothing.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetYLabel_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetYLabel(obj, label, color, fontSize, fontName, &
                                  rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: label
    !! text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetYLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                     set_y2label@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the label of the secondary y axis.
!
! Sets the text of the y2 axis label and marks the label as configured.
! The optional arguments change the style of the label.
! A style you leave out keeps its current value.
!
! If `label` is empty, the routine changes nothing.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetY2Label_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetY2Label(obj, label, color, fontSize, fontName, &
                                   rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: label
    !! text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetY2Label
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_zblabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D. and Shion Shimizu
! date:  2024-08-23
! summary:  Set the label of the z axis.
!
! Sets the text of the z axis label and marks the label as configured.
! The optional arguments change the style of the label.
! A style you leave out keeps its current value.
!
! If `label` is empty, the routine changes nothing.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetZLabel_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetZLabel(obj, label, color, fontSize, fontName, &
                                  rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: label
    !! text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetZLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                   set_zblabel@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-31
! summary:  Set the label of the colorbar.
!
! Sets the text of the colorbar label and marks the label as configured.
! The optional arguments change the style of the label.
! A style you leave out keeps its current value.
!
! If `label` is empty, the routine changes nothing.
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetCBLabel_test_1.F90)
!
! See also: [[GnuPlotOpt_:SetAxisLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetCBLabel(obj, label, color, fontSize, fontName, &
                                   rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: label
    !! text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetCBLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                       set_label@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-23
! summary:  Set the label of an axis chosen by name.
!
! Sets the text and style of the label of the axis given by `direction`.
! The routine calls the matching `SetXLabel`, `SetX2Label`, `SetYLabel`,
! `SetY2Label`, `SetZLabel` or `SetCBLabel`.
!
! The `direction` is `"X"`, `"X2"`, `"Y"`, `"Y2"`, `"Z"` or `"CB"` (the
! colorbar).
! The case of `direction` does not matter.
! Any other value changes nothing. In debug mode, it also raises a
! warning.
!
! Changes:
!   - 2025-12-22
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetAxisLabel_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/SetAxisLim_test_2.F90)
!   for the colorbar
!
! See also: [[GnuPlotOpt_:SetXLabel]], [[GnuPlotOpt_:SetCBLabel]]

INTERFACE
  MODULE SUBROUTINE obj_SetAxisLabel(obj, direction, label, color, &
                                     fontSize, fontName, rotate)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: direction
    !! axis name: X, X2, Y, Y2, Z or CB
    CHARACTER(*), INTENT(IN) :: label
    !! text of the label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
    !! color of the text
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fontName
    !! name of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fontSize
    !! size of the font
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rotate
    !! rotation of the text
  END SUBROUTINE obj_SetAxisLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                             reset_to_defaults@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary:  Reset all options to their defaults.
!
! Every option gets the value that `Initiate` gives it, also the output
! name, the title, the axes, the terminal, and the plot and splot
! options. The routine deallocates `options` and `scripts`.
! Only `obj%isInitiated` stays as it is.
!
! Changes:
!   - 2026-12-17: resets all options (it kept the output, title, axes,
!     terminal and splot options)
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/Reset_test_1.F90)
! - [test 2](|classes|GnuPlotOpt/examples/Reset_test_2.F90)
! - [test 3](|classes|GnuPlotOpt/examples/Reset_test_3.F90)

INTERFACE
  MODULE SUBROUTINE obj_Reset(obj)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
  END SUBROUTINE obj_Reset
END INTERFACE

!----------------------------------------------------------------------------
!                                         use_preset_configuration@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-22
! summary:  Switch the default preset on or off.
!
! Sets the component `useDefaultPreset` to `abool`.
! When it is `.TRUE.`, the plot script starts with the old default style.
! It has an effect only with the figure preset `"none"`; see
! [[GnuPlotOpt_:SetPreset]].
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/SetUseDefaultPreset_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetUseDefaultPreset(obj, abool)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    LOGICAL(LGT), INTENT(IN) :: abool
    !! `.TRUE.` to use the default preset
  END SUBROUTINE obj_SetUseDefaultPreset
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetPreset@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Selects a figure preset by its name
!
! A preset sets the look of a figure for a paper: the size, the gaps, the
! fonts, the ticks, the grid, the legend and the curve styles.
! The routine stores these values in `obj%style`.
! You can change them afterwards, for example `obj%style%panelHeight`.
!
! The names are:
!
! - `"paper_graph_1"`: 9 cm wide, half of the page width,
! - `"paper_graph_2"`: 14 cm wide, one and a half columns,
! - `"paper_graph_3"`: 19 cm wide, the full page width,
! - `"paper_cmap_1"`, `"paper_cmap_2"` and `"paper_cmap_3"`: the same
!   widths, for a colour map with [[GnuPlot_:contour]],
! - `"default"`: the preset of a new object. It has the values of
!   `"paper_graph_1"`; `contour` outside a multiplot uses the values of
!   `"paper_cmap_1"` for that plot,
! - `"none"`: no preset; the plot writes the old default style, see
!   `useDefaultPreset`.
!
! The case of the letters does not matter.
! An unknown name does not change the preset. It is an error in debug
! builds.
!
! With a preset, the plot does not use the settings of
! `useDefaultPreset`. The default palette of `contour` is `"lapaz"`.
!
! A colour map preset has no grid and no legend. It sets
! `splotOpts%paletteName` to `"lapaz"`; you can change it afterwards.
! If you select another kind of preset later, it removes the palette.
!
! Changes:
!   - 2026-12-23: Added the presets for colour maps
!   - 2026-12-24: `"default"` is the preset of a new object; `"none"`
!     switches the presets off
!
! Examples
!
! - [test 1](|classes|GnuPlot/examples/SetPreset_test_1.F90)
! - [test 2](|classes|GnuPlot/examples/SetPreset_test_2.F90)
!   with the colour map presets
!
! See also: [[GnuPlotStyle_]]

INTERFACE
  MODULE SUBROUTINE obj_SetPreset(obj, name)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the preset
  END SUBROUTINE obj_SetPreset
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-23
! summary:  Import the options from a toml table.
!
! Reads the options from `table` into `obj`.
! The table is the plot table itself, for example the `[plot]` node.
!
! The routine reads these keys. A missing key gives the default value.
!
! - `filename`, `output` and `commandline`
! - `options` and `scripts`, both arrays of strings
! - `useDefaultPreset`, `runAfterWrite` and `pauseAfterDraw`
! - `term`, a sub-table with `termType`, `termSize`, `termFont` and
!   `termFontSize`
! - `xAxisName`, `x2AxisName`, `yAxisName`, `y2AxisName`, `zAxisName`
!   and `cbAxisName`, which name the axis sub-tables
! - one sub-table per axis, with a `label` table and a `tick` table
! - `plotOpts`, a sub-table with `dataStyle` and `dataScale`
! - `splotOpts`, a sub-table with `fill`, `numLevels`, `levels` and
!   `paletteName`
! - `preset`, the name of a figure preset; see [[GnuPlotOpt_:SetPreset]]
!
! The next keys change the preset. The routine reads them after `preset`.
! A missing key keeps the value of the preset.
!
! - `size`, a sub-table with `width`, `panelHeight`, `rowGap`, `colGap`
!   and `leftMargin`, in cm
! - `font`, a sub-table with `name`, `axisLabel`, `tickLabel`, `legend`
!   and `panelLabel`; the sizes are in points
! - `grid`, a sub-table with `major` and `minor`
! - `ticks`, a sub-table with `minor` and `mirror`
! - `legend`, a sub-table with `position`
! - `panel`, a sub-table with `labelPosition`
! - `curve`, an array of tables with `title`, `lineWidth`, `color` and
!   `dashType`; the first table is for the first curve
!
! Without the key `preset`, the routine keeps the preset that the program
! selected. If no preset is active, it ignores these tables and raises a
! warning.
!
! The routine skips a missing axis sub-table.
! A `splotOpts` table replaces the old `levels`. Without the key
! `levels`, it removes them.
! Without the key `paletteName`, the palette is `"lapaz"`. With a colour
! map preset, it stays as it is.
! An axis name defaults to `x`, `x2`, `y`, `y2`, `z` and `cb`.
!
! Changes:
!   - 2026-12-23: reads `preset` and the tables that change it
!   - 2026-12-23: keeps the palette of a colour map preset
!   - 2026-12-24: the default palette is `"lapaz"`
!
! Examples
!
! - [test 2](|classes|GnuPlotOpt/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|GnuPlotOpt/examples/ImportFromToml_test_3.F90)
! - [test 4](|classes|GnuPlot/examples/SetPreset_test_1.F90)
!   with a preset
!
! See also: [[GnuPlotOpt_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table that holds the options
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-23
! summary:  Import the options from a toml file.
!
! Reads a toml file, finds the table named `tomlName`, and imports the
! options from it.
!
! Give the file either as an open `afile` or by its `filename`.
!
! @note
! In release builds the routine does not check that the file or the
! table exists. Make sure both are present.
! @endnote
!
! Examples
!
! - [test 1](|classes|GnuPlotOpt/examples/ImportFromToml_test_1.F90)
! - [test 4](|classes|GnuPlotOpt/examples/ImportFromToml_test_4.F90)
!
! See also: [[GnuPlotOpt_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(GnuPlotOpt_), INTENT(INOUT) :: obj
    !! the options object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table that holds the options
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! the toml file, already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, debug builds print the table; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE GnuPlotOpt_Class
