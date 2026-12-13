! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
!

#ifdef USE_PLPLOT
MODULE PLPlot_Class
USE GlobalData, ONLY: DFP, LGT, I4B
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
USE ParameterList, ONLY: ParameterList_
USE AbstractPlot_Class, ONLY: AbstractPlot_
USE EasyPlplot, ONLY: binData

IMPLICIT NONE

PRIVATE
PUBLIC :: binData

CHARACTER(*), PARAMETER :: modName = "PLPlot_Class"
CHARACTER(*), PARAMETER, PUBLIC :: PS_PLUS = "+"
CHARACTER(*), PARAMETER, PUBLIC :: PS_CROSS = "x"
CHARACTER(*), PARAMETER, PUBLIC :: PS_ASTERIC = "*"
CHARACTER(*), PARAMETER, PUBLIC :: PS_DOT = "."
CHARACTER(*), PARAMETER, PUBLIC :: PS_SQUARE = "s"
CHARACTER(*), PARAMETER, PUBLIC :: PS_STAR = "star"
CHARACTER(*), PARAMETER, PUBLIC :: PS_H_CIRCLE = "h_circle"
CHARACTER(*), PARAMETER, PUBLIC :: PS_H_SQUARE = "h_square"
CHARACTER(*), PARAMETER, PUBLIC :: PS_H_TRIAG_U = "h_triag_u"
CHARACTER(*), PARAMETER, PUBLIC :: PS_H_DIAMOND = "h_diamond"
CHARACTER(*), PARAMETER, PUBLIC :: PS_TRIAG_U = "triag_u"
CHARACTER(*), PARAMETER, PUBLIC :: PS_TRIAG_L = "triag_l"
CHARACTER(*), PARAMETER, PUBLIC :: PS_TRIAG_D = "triag_d"
CHARACTER(*), PARAMETER, PUBLIC :: PS_TRIAG_R = "triag_r"
CHARACTER(*), PARAMETER :: CODE_PS_PLUS = "#(140)"
CHARACTER(*), PARAMETER :: CODE_PS_CROSS = "#(141)"
CHARACTER(*), PARAMETER :: CODE_PS_ASTERIC = "#(142)"
CHARACTER(*), PARAMETER :: CODE_PS_DOT = "#(143)"
CHARACTER(*), PARAMETER :: CODE_PS_SQUARE = "#(144)"
CHARACTER(*), PARAMETER :: CODE_PS_STAR = "#(145)"
CHARACTER(*), PARAMETER :: CODE_PS_H_CIRCLE = "#(840)" !135
CHARACTER(*), PARAMETER :: CODE_PS_H_SQUARE = "#(841)"
CHARACTER(*), PARAMETER :: CODE_PS_H_TRIAG_U = "#(842)"
CHARACTER(*), PARAMETER :: CODE_PS_H_DIAMOND = "#(843)"
CHARACTER(*), PARAMETER :: CODE_PS_TRIAG_U = "#(852)"
CHARACTER(*), PARAMETER :: CODE_PS_TRIAG_L = "#(853)"
CHARACTER(*), PARAMETER :: CODE_PS_TRIAG_D = "#(854)"
CHARACTER(*), PARAMETER :: CODE_PS_TRIAG_R = "#(855)"

!----------------------------------------------------------------------------
!                                                                 PLPlot_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-11
! summary: Plot object that draws with the PLplot library.
!
! `PLPlot_` extends `AbstractPlot_`. It has no components of its own.
! The methods fall into these groups.
!
! - constructors
! - figure control
! - line plots
! - scatter
! - contour
! - color bar
! - bar
! - fill
! - quiver
! - surface
! - settings for limits, labels, ticks and legend
!
! You can use these point styles.
!
! - `"+"`: `PS_PLUS`
! - `"x"`: `PS_CROSS`
! - `"*"`: `PS_ASTERIC`
! - `"."`: `PS_DOT`
! - `"s"`: `PS_SQUARE`
! - `"star"`: `PS_STAR`
! - `"h_circle"`: `PS_H_CIRCLE`
! - `"h_square"`: `PS_H_SQUARE`
! - `"h_triag_u"`: `PS_H_TRIAG_U`
! - `"h_diamond"`: `PS_H_DIAMOND`
! - `"triag_u"`: `PS_TRIAG_U`
! - `"triag_l"`: `PS_TRIAG_L`
! - `"triag_d"`: `PS_TRIAG_D`
! - `"triag_r"`: `PS_TRIAG_R`
!
! You can use these line styles.
!
! - "-"
! - ":"
! - "--"
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Initiate_test_1.F90)
! - [test 2](|classes|PLPlot/examples/LinePlot_test_1.F90)

TYPE, EXTENDS(AbstractPlot_) :: PLPlot_
CONTAINS
  PRIVATE

  !@ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => Plot_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => Plot_Deallocate
  PROCEDURE, PUBLIC, PASS(obj) :: Display => Plot_Display

  !@PlotMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Show => plot_Show
  PROCEDURE, PUBLIC, PASS(obj) :: Figure => plot_Figure
  PROCEDURE, PUBLIC, PASS(obj) :: Subplot => plot_Subplot

  !@LinePlotMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Plot2D => plot_Plot2D
  PROCEDURE, PUBLIC, PASS(obj) :: ErrorBar => plot_ErrorBar
  PROCEDURE, PUBLIC, PASS(obj) :: Plot3D => plot_Plot3D
  PROCEDURE, PUBLIC, PASS(obj) :: line_plot_x1y1
  PROCEDURE, PUBLIC, PASS(obj) :: line_plot_x1y2
  GENERIC, PUBLIC :: LinePlot => line_plot_x1y1, line_plot_x1y2

  !@ScatterMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Scatter => plot_Scatter

  !@ContourMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Contour => plot_Contour
  PROCEDURE, PUBLIC, PASS(obj) :: Contourf => plot_Contourf

  !@ColorbarMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Colorbar => plot_Colorbar
  PROCEDURE, PUBLIC, PASS(obj) :: Colorbar2 => plot_Colorbar2

  !@BarMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Bar => plot_Bar
  PROCEDURE, PUBLIC, PASS(obj) :: Barh => plot_Barh
  PROCEDURE, PUBLIC, PASS(obj) :: Hist => plot_Hist

  !@FillMethods
  PROCEDURE, PUBLIC, PASS(obj) :: FillBetween => plot_FillBetween
  PROCEDURE, PUBLIC, PASS(obj) :: FillBetweenx => plot_FillBetweenx

  !@QuiverMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Quiver => plot_Quiver

  !@SurfaceMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Surface => plot_Surface
  PROCEDURE, PUBLIC, PASS(obj) :: Wireframe => plot_Wireframe

  !@SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetXlim => plot_SetXlim
  PROCEDURE, PUBLIC, PASS(obj) :: SetYlim => plot_SetYlim
  PROCEDURE, PUBLIC, PASS(obj) :: SetXYlim => plot_SetXYlim
  PROCEDURE, PUBLIC, PASS(obj) :: SetXYZlim => plot_SetXYZlim
  PROCEDURE, PUBLIC, PASS(obj) :: SetTitle => plot_SetTitle
  PROCEDURE, PUBLIC, PASS(obj) :: SetXLabel => plot_SetXLabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetYLabel => plot_SetYLabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetXYLabel => plot_SetXYLabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetXYZLabel => plot_SetXYZLabel
  PROCEDURE, PUBLIC, PASS(obj) :: SetLabels => plot_SetLabels
  PROCEDURE, PUBLIC, PASS(obj) :: SetTicks => plot_SetTicks
  PROCEDURE, PUBLIC, PASS(obj) :: SetXTicks => plot_SetXTicks
  PROCEDURE, PUBLIC, PASS(obj) :: SetYTicks => plot_SetYTicks
  PROCEDURE, PUBLIC, PASS(obj) :: SetLegend => plot_SetLegend
  PROCEDURE, PUBLIC, PASS(obj) :: Set => plot_Set
END TYPE PLPlot_

PUBLIC :: PLPlot_

!----------------------------------------------------------------------------
!                                                            PLPlotPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a [[PLPlot_]] object.
!
! Use it to build arrays of pointers to plot objects.

TYPE :: PLPlotPointer_
  CLASS(PLPlot_), POINTER :: ptr => NULL()
  !! pointer to the plot object; null by default
END TYPE PLPlotPointer_

PUBLIC :: PLPlotPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Initiates the plot object.
!
! This routine sets the plot engine to PLplot.
! It does not read `param`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Initiate_test_1.F90)
!
! See also: [[PLPlot_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE Plot_Initiate(obj, param)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
    !! plot object
    TYPE(ParameterList_), OPTIONAL, INTENT(IN) :: param
    !! parameters; not used
  END SUBROUTINE Plot_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Resets the plot object.
!
! This routine sets the plot engine to PLplot.
! The object holds no other data.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Deallocate_test_1.F90)
!
! See also: [[PLPlot_:Initiate]]

INTERFACE
  MODULE SUBROUTINE Plot_Deallocate(obj)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
    !! plot object
  END SUBROUTINE Plot_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Display@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Displays the content of the plot object.
!
! This routine prints the line `# PLOT ENGINE : PLPLOT`.
! It writes to the screen, or to the unit `unitno` if present.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Plot_Display(obj, msg, unitno)
    CLASS(PLPlot_), INTENT(IN) :: obj
    !! plot object
    CHARACTER(*), INTENT(IN) :: msg
    !! message to print with the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; default is the screen
  END SUBROUTINE Plot_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetDeviceName@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the PLplot device name for the extension of a file name.
!
! The case of the extension does not matter.
! The supported extensions are `pdf`, `png`, `ps`, `eps`, `svg`, `jpeg`
! and `jpg`.
! The device name depends on the system.
! `macOS` uses the cairo devices, for example `pdfcairo` for `pdf`.
! Other systems use, for example, `pngqt` for `png`.
!
! @note
! For any other extension, the result is not set.
! @endnote
!
! Returns:
!   ans : String - name of the PLplot device
!
! See also: [[PLPlot_:LinePlot]], [[PLPlot_:Set]]

INTERFACE
  MODULE FUNCTION GetDeviceName(filename) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: filename
    !! file name with an extension, such as `fig.png`
    TYPE(String) :: ans
    !! name of the PLplot device
  END FUNCTION GetDeviceName
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Show@PlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shows the current figure.
!
! This routine finishes the figure and displays it, or writes it to the
! file chosen earlier with `Set`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Show_test_1.F90)
!
! See also: [[PLPlot_:Figure]], [[PLPlot_:Set]]

INTERFACE
  MODULE SUBROUTINE plot_Show(obj)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
    !! plot object
  END SUBROUTINE plot_Show
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Figure@PlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Starts a new figure.
!
! Call this routine before you add plots to a new figure.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Figure_test_1.F90)
!
! See also: [[PLPlot_:Subplot]], [[PLPlot_:Show]]

INTERFACE
  MODULE SUBROUTINE plot_Figure(obj)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
    !! plot object
  END SUBROUTINE plot_Figure
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Subplot@PlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Selects one cell of a grid of subplots in the current figure.
!
! The routine divides the figure into a grid of `ncol` by `nrow` cells.
! It makes cell number `i` the active plot area.
!
! @note
! The routine hands `ncol` to the argument `ny` of the `EasyPlplot`
! routine `Subplot`, and `nrow` to `nx`. Check the layout of your figure when
! `ncol` and `nrow` differ.
! @endnote
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Subplot_test_1.F90)
!
! See also: [[PLPlot_:Figure]]

INTERFACE
  MODULE SUBROUTINE plot_Subplot(obj, ncol, nrow, i, aspect, is3D)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
    !! plot object
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of the grid
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of the grid
    INTEGER(I4B), INTENT(IN) :: i
    !! cell number to make active
    REAL(DFP), OPTIONAL, INTENT(IN) :: aspect
    !! aspect ratio of the plot area
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: is3D
    !! if true, the cell holds a 3D plot
  END SUBROUTINE plot_Subplot
END INTERFACE

!----------------------------------------------------------------------------
!                                                   LinePlot@LinePlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plots one line `y` against `x` and writes it to a file.
!
! This routine makes a complete figure in one call.
! It is one specific procedure of the generic `LinePlot`.
!
! 1. It picks the output device from the extension of `filename`.
! 2. It sets the page, colormap and figure size.
! 3. It opens a single plot area.
! 4. It sets the axis limits.
! 5. It draws the line and the points.
! 6. It draws the ticks, the labels and the title.
! 7. It closes the plot, which finishes the file.
!
! If `xmin` is absent, the lower x limit is the smallest `x` minus
! 10 percent of its absolute value.
! If `xmax` is absent, the upper x limit is the largest `x` plus 10 percent
! of its absolute value.
! The y limits `ymin` and `ymax` follow the same rule with `y`.
! Absent labels and title are empty.
!
! @note
! The extension of `filename` must be one that [[PLPlot_:GetDeviceName]]
! knows. Otherwise the device is not set.
! @endnote
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/LinePlot_test_1.F90)
! - [test 2](|classes|PLPlot/examples/LinePlot_test_2.F90)
!
! See also: [[PLPlot_:Plot2D]], [[PLPlot_:SetXYlim]], [[PLPlot_:SetTicks]],
! [[PLPlot_:SetLabels]]

INTERFACE
  MODULE SUBROUTINE line_plot_x1y1(obj, x, y, filename, xmin, ymin, xmax, &
        ymax, fontScaling, isWhiteOnBlack, isTransparent, colormap, figSize, &
           lineColor, lineType, lineWidth, pointColor, pointType, pointSize, &
                               dx, dy, isLogX, isLogY, tickColor, tickWidth, &
                                   xlabel, ylabel, title, labelColor)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
    !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x coordinates of the points
    REAL(DFP), INTENT(IN) :: y(:)
    !! y coordinates of the points, same size as `x`
    CHARACTER(*), INTENT(IN) :: filename
    !! output file name, its extension selects the file format
    REAL(DFP), OPTIONAL, INTENT(IN) :: xmin, xmax
    !! lower and upper x limits
    REAL(DFP), OPTIONAL, INTENT(IN) :: ymin, ymax
    !! lower and upper y limits
    REAL(DFP), OPTIONAL, INTENT(IN) :: fontScaling
    !! scale factor for the font size
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isWhiteOnBlack
    !! if true, draws white on a black background
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTransparent
    !! if true, the background is transparent
    CHARACTER(*), OPTIONAL, INTENT(IN) :: colormap
    !! "CoolWarm", "Gray", "BlueYellow", "BlueRed", "Radar"
    !! "HighFreq", "LowFreq"
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: figSize(:)
    !! figure size in pixels
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
    !! "w", "k", "r", "g" etc.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineType
    !! "-", ":", "--"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
    !! line width
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointColor
    !! "w", "k", "r", "g" etc.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointType
    !! "+", "x", "*", "."
    REAL(DFP), OPTIONAL, INTENT(IN) :: pointSize
    !! point size
    REAL(DFP), OPTIONAL, INTENT(IN) :: dx
    !! spacing between x ticks
    REAL(DFP), OPTIONAL, INTENT(IN) :: dy
    !! spacing between y ticks
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLogX
    !! is x axis log
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLogY
    !! is y axis log
    CHARACTER(*), OPTIONAL, INTENT(IN) :: tickColor
    !! color of x and y tick
    REAL(DFP), OPTIONAL, INTENT(IN) :: tickWidth
    !! tick width
    CHARACTER(*), OPTIONAL, INTENT(IN) :: xlabel
    !! x axis label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: ylabel
    !! y axis label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: title
    !! plot title
    CHARACTER(*), OPTIONAL, INTENT(IN) :: labelColor
    !! color of the labels and the title
  END SUBROUTINE line_plot_x1y1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  LinePlot@LinePlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plots several lines against one `x` and writes them to a file.
!
! This routine makes a complete figure with a legend in one call.
! It is one specific procedure of the generic `LinePlot`.
! Column `y(:, j)` is the `j`-th line.
!
! The output device follows the extension of `filename`.
! The supported extensions are `pdf`, `png`, `ps`, `eps`, `svg`, `jpeg`
! and `jpg`.
!
! If a limit is absent, the routine takes the smallest or largest data
! value. It then moves that value outwards by 10 percent of its
! absolute value.
! The x limits use `x`. The y limits use all of `y`.
!
! If you give `legendTexts`, it needs one entry for each line.
! Otherwise the legend reads `data_1`, `data_2` and so on.
!
! @note
! The routine checks that `isPoint` is present. It never reads its value.
! @endnote
!
! @note
! `pointSize` has no effect.
! @endnote
!
! Examples
!
! - [test 2](|classes|PLPlot/examples/LinePlot_test_2.F90)
!
! See also: [[PLPlot_:Plot2D]]

INTERFACE
  MODULE SUBROUTINE line_plot_x1y2(obj, x, y, filename, &
      xlabel, ylabel, legendTexts, title, lineWidth, xmin, ymin, xmax, ymax, &
                                   isPoint, pointSize, pointType)
    CLASS(PLPlot_), INTENT(IN) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates, shared by all lines
    REAL(DFP), INTENT(IN) :: y(:, :)
  !! y coordinates, shape `SIZE(x)` by the number of lines
    CHARACTER(*), INTENT(IN) :: filename
  !! output file name, its extension selects the file format
    CHARACTER(*), OPTIONAL, INTENT(IN) :: xlabel
  !! x axis label; default "X-Axis"
    CHARACTER(*), OPTIONAL, INTENT(IN) :: ylabel
  !! y axis label; default "Y-Axis"
    TYPE(String), OPTIONAL, INTENT(IN) :: legendTexts(:)
  !! legend text of each line
    CHARACTER(*), OPTIONAL, INTENT(IN) :: title
  !! plot title; default "Title"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! line width; default 2.0
    REAL(DFP), OPTIONAL, INTENT(IN) :: xmin, xmax
  !! lower and upper x limits
    REAL(DFP), OPTIONAL, INTENT(IN) :: ymin, ymax
  !! lower and upper y limits
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPoint
  !! if present, draws points on the lines too
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: pointSize
  !! not used
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointType
  !! point style; default is a PLplot symbol code
  END SUBROUTINE line_plot_x1y2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Plot2D@LinePlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws a line and points in the current plot area.
!
! The line passes through the points `(x(i), y(i))`.
! Use the point arguments to draw markers at the points.
! The point and line styles appear in [[PLPlot_]].
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Plot2D_test_1.F90)
!
! See also: [[PLPlot_:LinePlot]], [[PLPlot_:Plot3D]],
! [[PLPlot_:Scatter]]

INTERFACE
  MODULE SUBROUTINE plot_Plot2D(obj, x, y, lineColor, lineType, &
                                lineWidth, pointColor, pointType, pointSize)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates of the points
    REAL(DFP), INTENT(IN) :: y(:)
  !! y coordinates of the points, same size as `x`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
  !! line color, such as "r" or "k"
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineType
  !! line style, such as "-", ":" or "--"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! line width
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointColor
  !! point color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointType
  !! point style, such as "+", "x" or "*"
    REAL(DFP), OPTIONAL, INTENT(IN) :: pointSize
  !! point size
  END SUBROUTINE plot_Plot2D
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Errorbar@LinePlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws error bars at the given points.
!
! Use `xerr` for bars along x and `yerr` for bars along y.
! Give one or both.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/ErrorBar_test_1.F90)
!
! See also: [[PLPlot_:Plot2D]]

INTERFACE
  MODULE SUBROUTINE plot_ErrorBar(obj, x, y, xerr, yerr, &
                                  lineColor, lineType, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates of the points
    REAL(DFP), INTENT(IN) :: y(:)
  !! y coordinates of the points, same size as `x`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xerr(:)
  !! size of the error bar along x, same size as `x`
    REAL(DFP), OPTIONAL, INTENT(IN) :: yerr(:)
  !! size of the error bar along y, same size as `x`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
  !! color of the bars
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineType
  !! line style of the bars, see [[PLPlot_]]
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! line width of the bars
  END SUBROUTINE plot_ErrorBar
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Plot3D@LinePlotMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws a line and points in 3D axes.
!
! The line passes through the points `(x(i), y(i), z(i))`.
! Make the active plot area 3D first, with `is3D` in
! [[PLPlot_:Subplot]].
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Plot3D_test_1.F90)
!
! See also: [[PLPlot_:Plot2D]], [[PLPlot_:Subplot]]

INTERFACE
  MODULE SUBROUTINE plot_Plot3D(obj, x, y, z, lineColor, lineType, &
                                lineWidth, pointColor, pointType, pointSize)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates of the points
    REAL(DFP), INTENT(IN) :: y(:)
  !! y coordinates of the points, same size as `x`
    REAL(DFP), INTENT(IN) :: z(:)
  !! z coordinates of the points, same size as `x`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
  !! line color, such as "r" or "k"
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineType
  !! line style, see [[PLPlot_]]
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! line width
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointColor
  !! point color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointType
  !! point style, see [[PLPlot_]]
    REAL(DFP), OPTIONAL, INTENT(IN) :: pointSize
  !! point size
  END SUBROUTINE plot_Plot3D
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Scatter@ScatterMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws points at the given coordinates.
!
! If `c` is present, it sets the color of each point.
! If `s` is present, it sets the size of each point.
! The point styles appear in [[PLPlot_]].
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Scatter_test_1.F90)
!
! See also: [[PLPlot_:Plot2D]]

INTERFACE
  MODULE SUBROUTINE plot_Scatter(obj, x, y, c, s, pointColor, &
                                 pointType, pointSize)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x data
    REAL(DFP), INTENT(IN) :: y(:)
  !! y data, same size as `x`
    REAL(DFP), OPTIONAL, INTENT(IN) :: c(:)
  !! data for smooth coloring
    REAL(DFP), OPTIONAL, INTENT(IN) :: s(:)
  !! data for marker scaling
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointColor
  !! point color
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pointType
  !! point type
    REAL(DFP), OPTIONAL, INTENT(IN) :: pointSize
  !! point size
  END SUBROUTINE plot_Scatter
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Contour@ContourMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws contour lines of grid data.
!
! The value `z(i, j)` belongs to the point `(x(i), y(j))`.
! The lines show `N` levels of `z`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Contour_test_1.F90)
!
! See also: [[PLPlot_:Contourf]]

INTERFACE
  MODULE SUBROUTINE plot_Contour(obj, x, y, z, N, lineColor, &
                                 lineType, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
    !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x-coordinates of data
    REAL(DFP), INTENT(IN) :: y(:)
    !! y-coordinates of data
    REAL(DFP), INTENT(IN) :: z(:, :)
    !! Data for contouring
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
    !! Number of levels to use in contour
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
    !! Color of contour lines
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineType
    !! Style of contour lines
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
    !! Width of contour lines
  END SUBROUTINE plot_Contour
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Contourf@ContourMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Fills the regions between contour levels of grid data.
!
! The value `z(i, j)` belongs to the point `(x(i), y(j))`.
! Each region between two levels gets one color.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Contourf_test_1.F90)
!
! See also: [[PLPlot_:Contour]], [[PLPlot_:Colorbar]],
! [[PLPlot_:Colorbar2]]

INTERFACE
  MODULE SUBROUTINE plot_Contourf(obj, x, y, z, N)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x-coordinates of data
    REAL(DFP), INTENT(IN) :: y(:)
  !! y-coordinates of data
    REAL(DFP), INTENT(IN) :: z(:, :)
  !! Data for contouring, shape `SIZE(x)` by `SIZE(y)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
  !! number of levels; if absent, the plot library picks the default
  END SUBROUTINE plot_Contourf
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Colorbar@ColorbarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a color bar above the plot.
!
! The color bar shows `N` color levels computed from the range of `z`.
! Call it after [[PLPlot_:Contourf]], with the same `z` and `N`.
! `leftLabel` and `rightLabel` label the two ends of the bar.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Colorbar_test_1.F90)
!
! See also: [[PLPlot_:Colorbar2]], [[PLPlot_:Contourf]]

INTERFACE
  MODULE SUBROUTINE plot_Colorbar(obj, z, N, leftLabel, rightLabel)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: z(:, :)
  !! data used for levels computation
    INTEGER(I4B), INTENT(IN) :: N
  !! number of levels to compute
    CHARACTER(*), OPTIONAL, INTENT(IN) :: leftLabel
  !! Label for left side of the colorbar
    CHARACTER(*), OPTIONAL, INTENT(IN) :: rightLabel
  !! Label for right side of color bar
  END SUBROUTINE plot_Colorbar
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Colorbar2@ColorbarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a color bar to the right of the plot.
!
! The color bar shows `N` color levels computed from the range of `z`.
! Call it after [[PLPlot_:Contourf]], with the same `z` and `N`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Colorbar2_test_1.F90)
!
! See also: [[PLPlot_:Colorbar]], [[PLPlot_:Contourf]]

INTERFACE
  MODULE SUBROUTINE plot_Colorbar2(obj, z, N, leftLabel, rightLabel)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: z(:, :)
  !! data used for levels computation
    INTEGER(I4B), INTENT(IN) :: N
  !! number of levels to compute
    CHARACTER(*), OPTIONAL, INTENT(IN) :: leftLabel
  !! Label for left side of the colorbar
    CHARACTER(*), OPTIONAL, INTENT(IN) :: rightLabel
  !! Label for right side of color bar
  END SUBROUTINE plot_Colorbar2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Bar@BarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws vertical bars in the current plot area.
!
! The middle of each bar sits at an entry of `x`.
! Its top is the matching entry of `y`.
! If `c` is present, it sets the color of the bars.
! Otherwise all bars use `fillColor`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Bar_test_1.F90)
!
! See also: [[PLPlot_:Barh]], [[PLPlot_:Hist]]

INTERFACE
  MODULE SUBROUTINE plot_Bar(obj, x, y, c, relWidth, fillColor, &
                             fillPattern, lineColor, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x-positions of the bars' centers
    REAL(DFP), INTENT(IN) :: y(:)
  !! y-positions of the bars' tops, same size as `x`
    REAL(DFP), INTENT(IN), OPTIONAL :: c(:)
  !! Color scale for bars
    REAL(DFP), INTENT(IN), OPTIONAL :: relWidth
  !! Relative width of bars (default 0.8)
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fillColor
  !! Color of bar fills
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fillPattern
  !! Pattern of bar fills
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
  !! Color of lines around bars
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! Width of lines around bars
  END SUBROUTINE plot_Bar
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Barh@BarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws horizontal bars in the current plot area.
!
! The middle of each bar sits at an entry of `y`.
! Its end is the matching entry of `x`.
! If `c` is present, it sets the color of the bars.
! Otherwise all bars use `fillColor`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Barh_test_1.F90)
!
! See also: [[PLPlot_:Bar]], [[PLPlot_:Hist]]

INTERFACE
  MODULE SUBROUTINE plot_Barh(obj, y, x, c, relWidth, fillColor, &
                              fillPattern, lineColor, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: y(:)
  !! y positions of the bar centers
    REAL(DFP), INTENT(IN) :: x(:)
  !! x positions of the bar ends, same size as `y`
    REAL(DFP), OPTIONAL, INTENT(IN) :: c(:)
  !! color values of the bars
    REAL(DFP), OPTIONAL, INTENT(IN) :: relWidth
  !! width of the bars relative to their spacing
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fillColor
  !! fill color of the bars
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fillPattern
  !! fill pattern of the bars
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
  !! color of the lines around the bars
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! width of the lines around the bars
  END SUBROUTINE plot_Barh
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Hist@BarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws a histogram of the data `d`.
!
! The routine sorts the values of `d` into bins.
! It draws one bar for each bin.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Hist_test_1.F90)
!
! See also: [[PLPlot_:Bar]], [[PLPlot_:Barh]]

INTERFACE
MODULE SUBROUTINE plot_Hist(obj, d, N, db, relWidth, fillColor, fillPattern, &
                                                       & lineColor, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: d(:)
  !! data to sort into bins
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
  !! number of bins
    REAL(DFP), OPTIONAL, INTENT(IN) :: db(2)
  !! lower and upper boundary of the bin range
    REAL(DFP), OPTIONAL, INTENT(IN) :: relWidth
  !! width of the bars relative to the bin width; default 0.8
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fillColor
  !! fill color of the bars
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fillPattern
  !! fill pattern of the bars
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
  !! color of the lines around the bars
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! width of the lines around the bars
  END SUBROUTINE plot_Hist
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FillBetween@FillMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Fills the area between two curves that depend on x.
!
! The area lies between the curves `(x(i), y1(i))` and `(x(i), y0(i))`.
! `y0` is optional.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/FillBetween_test_1.F90)
!
! See also: [[PLPlot_:FillBetweenx]]

INTERFACE
  MODULE SUBROUTINE plot_FillBetween(obj, x, y1, y0, fillColor, &
                                     fillPattern, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates of the curves
    REAL(DFP), INTENT(IN) :: y1(:)
  !! y coordinates of the first curve, same size as `x`
    REAL(DFP), INTENT(IN), OPTIONAL :: y0(:)
  !! y coordinates of the second curve, same size as `x`
    CHARACTER(*), INTENT(IN), OPTIONAL :: fillColor
  !! fill color
    CHARACTER(*), INTENT(IN), OPTIONAL :: fillPattern
  !! fill pattern
    REAL(DFP), INTENT(IN), OPTIONAL :: lineWidth
  !! width of the line around the fill
  END SUBROUTINE plot_FillBetween
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FillBetween@FillMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Fills the area between two curves that depend on y.
!
! The area lies between the curves `(x1(i), y(i))` and `(x0(i), y(i))`.
! `x0` is optional.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/FillBetweenx_test_1.F90)
!
! See also: [[PLPlot_:FillBetween]]

INTERFACE
  MODULE SUBROUTINE plot_FillBetweenx(obj, y, x1, x0, fillColor, &
    & fillPattern, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: y(:)
  !! y coordinates of the curves
    REAL(DFP), INTENT(IN) :: x1(:)
  !! x coordinates of the first curve, same size as `y`
    REAL(DFP), INTENT(IN), OPTIONAL :: x0(:)
  !! x coordinates of the second curve, same size as `y`
    CHARACTER(*), INTENT(IN), OPTIONAL :: fillColor
  !! fill color
    CHARACTER(*), INTENT(IN), OPTIONAL :: fillPattern
  !! fill pattern
    REAL(DFP), INTENT(IN), OPTIONAL :: lineWidth
  !! width of the line around the fill
  END SUBROUTINE plot_FillBetweenx
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Quiver@QuiverMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws a field of arrows on a grid in the current plot area.
!
! The arrow at grid point `(x(i), y(j))` has the components
! `u(i, j)` and `v(i, j)`.
! If `c` is present, it sets the color of each arrow.
! If `s` is present, it sets the scale of each arrow.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Quiver_test_1.F90)
!
! See also: [[PLPlot_:Plot2D]]

INTERFACE
  MODULE SUBROUTINE plot_Quiver(obj, x, y, u, v, s, c, scaling, &
                                lineColor, lineType, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates of the grid
    REAL(DFP), INTENT(IN) :: y(:)
  !! y coordinates of the grid
    REAL(DFP), INTENT(IN) :: u(:, :)
  !! x components of the arrows, shape `SIZE(x)` by `SIZE(y)`
    REAL(DFP), INTENT(IN) :: v(:, :)
  !! y components of the arrows, same shape as `u`
    REAL(DFP), INTENT(IN), OPTIONAL :: s(:, :)
  !! scale of each arrow, same shape as `u`
    REAL(DFP), INTENT(IN), OPTIONAL :: c(:, :)
  !! color value of each arrow, same shape as `u`
    REAL(DFP), INTENT(IN), OPTIONAL :: scaling
  !! arrow scaling.
  !! A value below 0 scales automatically, then applies the value.
  !! 0 scales automatically.
  !! A value above 0 applies the value directly.
    CHARACTER(*), INTENT(IN), OPTIONAL :: lineColor
  !! arrow color
    CHARACTER(*), INTENT(IN), OPTIONAL :: lineType
  !! arrow line style
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! arrow line width
  END SUBROUTINE plot_Quiver
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Surface@SurfaceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws a colored surface of grid data in 3D axes.
!
! The surface shows `z(i, j)` over the grid point `(x(i), y(j))`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Surface_test_1.F90)
!
! See also: [[PLPlot_:Wireframe]]

INTERFACE
  MODULE SUBROUTINE plot_Surface(obj, x, y, z, N, lineType)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates of the grid
    REAL(DFP), INTENT(IN) :: y(:)
  !! y coordinates of the grid
    REAL(DFP), INTENT(IN) :: z(:, :)
  !! heights, shape `SIZE(x)` by `SIZE(y)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: N
  !! number of color levels of the surface
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineType
  !! style of the grid lines; `"-"` draws them, `""` hides them
  END SUBROUTINE plot_Surface
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Wireframe@SurfaceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Draws a wireframe of grid data in 3D axes.
!
! The wireframe shows the surface `z(i, j)` over the grid point
! `(x(i), y(j))`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Wireframe_test_1.F90)
!
! See also: [[PLPlot_:Surface]]

INTERFACE
  MODULE SUBROUTINE plot_Wireframe(obj, x, y, z, lineColor)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(:)
  !! x coordinates of the grid
    REAL(DFP), INTENT(IN) :: y(:)
  !! y coordinates of the grid
    REAL(DFP), INTENT(IN) :: z(:, :)
  !! heights, shape `SIZE(x)` by `SIZE(y)`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lineColor
  !! line color
  END SUBROUTINE plot_Wireframe
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetXlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the x limits of the current plot area.
!
! This routine sets the lower limit `xmin` and the upper limit `xmax`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetXlim_test_1.F90)
!
! See also: [[PLPlot_:SetYlim]], [[PLPlot_:SetXYlim]]

INTERFACE
  MODULE SUBROUTINE plot_SetXlim(obj, xmin, xmax)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: xmin
  !! lower x limit
    REAL(DFP), INTENT(IN) :: xmax
  !! upper x limit
  END SUBROUTINE plot_SetXlim
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetYlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the y limits of the current plot area.
!
! This routine sets the lower limit `ymin` and the upper limit `ymax`.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetYlim_test_1.F90)
!
! See also: [[PLPlot_:SetXlim]], [[PLPlot_:SetXYlim]]

INTERFACE
  MODULE SUBROUTINE plot_SetYlim(obj, ymin, ymax)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: ymin
  !! lower y limit
    REAL(DFP), INTENT(IN) :: ymax
  !! upper y limit
  END SUBROUTINE plot_SetYlim
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetXYlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the x and y limits of the current plot area.
!
! The first entry of `x` is the lower x limit.
! The second entry is the upper x limit.
! `y` works the same way for the y axis.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetXYlim_test_1.F90)
!
! See also: [[PLPlot_:SetXlim]], [[PLPlot_:SetYlim]],
! [[PLPlot_:SetXYZlim]]

INTERFACE
  MODULE SUBROUTINE plot_SetXYlim(obj, x, y)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(2)
  !! lower and upper x limits
    REAL(DFP), INTENT(IN) :: y(2)
  !! lower and upper y limits
  END SUBROUTINE plot_SetXYlim
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetXYZlim@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the x, y and z limits of a 3D plot area.
!
! The first entry of `x` is the lower x limit.
! The second entry is the upper x limit.
! `y` and `z` work the same way for the y and z axes.
!
! You can also set the view angles and the zoom of the 3D plot.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetXYZlim_test_1.F90)
!
! See also: [[PLPlot_:SetXYlim]], [[PLPlot_:SetXYZLabel]]

INTERFACE
  MODULE SUBROUTINE plot_SetXYZlim(obj, x, y, z, altitude, azimuth, zoom)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), INTENT(IN) :: x(2)
  !! lower and upper x limits
    REAL(DFP), INTENT(IN) :: y(2)
  !! lower and upper y limits
    REAL(DFP), INTENT(IN) :: z(2)
  !! lower and upper z limits
    REAL(DFP), OPTIONAL, INTENT(IN) :: altitude
  !! altitude angle of the view, in degrees
    REAL(DFP), OPTIONAL, INTENT(IN) :: azimuth
  !! azimuth angle of the view, in degrees
    REAL(DFP), OPTIONAL, INTENT(IN) :: zoom
  !! zoom ratio, default 1.0
  END SUBROUTINE plot_SetXYZlim
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetXLabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the label of the x axis.
!
! The text of the label is `label`.
! You can pass `color` to set the color of the label.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetXLabel_test_1.F90)
!
! See also: [[PLPlot_:SetYLabel]], [[PLPlot_:SetXYLabel]]

INTERFACE
  MODULE SUBROUTINE plot_SetXLabel(obj, label, color)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), INTENT(IN) :: label
  !! text of the x label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of the label
  END SUBROUTINE plot_SetXLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetYLabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the label of the y axis.
!
! The text of the label is `label`.
! You can pass `color` to set the color of the label.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetYLabel_test_1.F90)
!
! See also: [[PLPlot_:SetXLabel]], [[PLPlot_:SetXYLabel]]

INTERFACE
  MODULE SUBROUTINE plot_SetYLabel(obj, label, color)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), INTENT(IN) :: label
  !! text of the y label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of the label
  END SUBROUTINE plot_SetYLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetXYLabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the labels of the x and y axes.
!
! The x label is `xLabel` and the y label is `yLabel`.
! The optional `color` applies to both labels.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetXYLabel_test_1.F90)
!
! See also: [[PLPlot_:SetXLabel]], [[PLPlot_:SetYLabel]],
! [[PLPlot_:SetLabels]]

INTERFACE
  MODULE SUBROUTINE plot_SetXYLabel(obj, xLabel, yLabel, color)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), INTENT(IN) :: xLabel
  !! text of the x label
    CHARACTER(*), INTENT(IN) :: yLabel
  !! text of the y label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of both labels
  END SUBROUTINE plot_SetXYLabel
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetXYZLabel@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the labels of the x, y and z axes of a 3D plot.
!
! The labels are `xLabel`, `yLabel` and `zLabel`.
! The optional `color` applies to all three labels.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetXYZLabel_test_1.F90)
!
! See also: [[PLPlot_:SetXYLabel]], [[PLPlot_:SetXYZlim]]

INTERFACE
  MODULE SUBROUTINE plot_SetXYZLabel(obj, xLabel, yLabel, zLabel, color)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), INTENT(IN) :: xLabel
  !! text of the x label
    CHARACTER(*), INTENT(IN) :: yLabel
  !! text of the y label
    CHARACTER(*), INTENT(IN) :: zLabel
  !! text of the z label
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of all labels
  END SUBROUTINE
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetTitle@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the title of the plot.
!
! The text of the title is `label`.
! You can pass `color` to set the color of the title.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetTitle_test_1.F90)
!
! See also: [[PLPlot_:SetLabels]]

INTERFACE
  MODULE SUBROUTINE plot_SetTitle(obj, label, color)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), INTENT(IN) :: label
  !! text of the title
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of the title
  END SUBROUTINE plot_SetTitle
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetLabels@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the x label, the y label and the title in one call.
!
! The optional `color` applies to all three texts.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetLabels_test_1.F90)
!
! See also: [[PLPlot_:SetXYLabel]], [[PLPlot_:SetTitle]]

INTERFACE
  MODULE SUBROUTINE plot_SetLabels(obj, xlabel, ylabel, title, color)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), INTENT(IN) :: xlabel
  !! text of the x label
    CHARACTER(*), INTENT(IN) :: ylabel
  !! text of the y label
    CHARACTER(*), INTENT(IN) :: title
  !! text of the title
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of the labels and the title
  END SUBROUTINE plot_SetLabels
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetXticks@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the ticks of the x axis.
!
! All arguments except `obj` are optional.
! `d` sets the spacing between ticks.
! If `isLogScale` is true, the ticks and labels use a log scale.
! `isPrimary` and `isSecondary` choose which axes draw the ticks.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetXTicks_test_1.F90)
!
! See also: [[PLPlot_:SetYticks]], [[PLPlot_:SetTicks]]

INTERFACE
  MODULE SUBROUTINE plot_SetXticks(obj, d, islogScale, isPrimary, &
    & isSecondary, color, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), OPTIONAL, INTENT(IN) :: d
  !! spacing between ticks
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLogScale
  !! if true, use log ticks and labels
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPrimary
  !! if true, draw the primary axis
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSecondary
  !! if true, draw the secondary axis
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of the ticks, the box and the labels
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! line width of the ticks and the box
  END SUBROUTINE plot_SetXticks
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetYticks@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the ticks of the y axis.
!
! All arguments except `obj` are optional.
! `d` sets the spacing between ticks.
! If `isLogScale` is true, the ticks and labels use a log scale.
! `isPrimary` and `isSecondary` choose which axes draw the ticks.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetYTicks_test_1.F90)
!
! See also: [[PLPlot_:SetXticks]], [[PLPlot_:SetTicks]]

INTERFACE
  MODULE SUBROUTINE plot_SetYticks(obj, d, islogScale, isPrimary, &
    & isSecondary, color, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), OPTIONAL, INTENT(IN) :: d
  !! spacing between ticks
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLogScale
  !! if true, use log ticks and labels
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPrimary
  !! if true, draw the primary axis
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSecondary
  !! if true, draw the secondary axis
    CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! color of the ticks, the box and the labels
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidth
  !! line width of the ticks and the box
  END SUBROUTINE plot_SetYticks
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetTicks@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the ticks of the x and y axes.
!
! All arguments except `obj` are optional.
! `dx` and `dy` set the spacing between ticks on each axis.
! If `isLogX` or `isLogY` is true, that axis uses log ticks and labels.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetTicks_test_1.F90)
!
! See also: [[PLPlot_:SetXticks]], [[PLPlot_:SetYticks]]

INTERFACE
MODULE SUBROUTINE plot_SetTicks(obj, dx, dy, isLogX, isLogY, color, lineWidth)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    REAL(DFP), OPTIONAL, INTENT(IN) :: dx
  !! spacing between ticks on the x axis
    REAL(DFP), OPTIONAL, INTENT(IN) :: dy
  !! spacing between ticks on the y axis
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLogX
  !! if true, use log ticks and labels on the x axis
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLogY
  !! if true, use log ticks and labels on the y axis
    CHARACTER(*), INTENT(IN), OPTIONAL :: color
  !! color of the ticks, the box and the labels
    REAL(DFP), OPTIONAL, INTENT(IN) :: linewidth
  !! line width of the ticks and the box
  END SUBROUTINE plot_SetTicks
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetLegend@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Adds a legend to the current plot area.
!
! Adds a legend in the given corner of the plot area.
! Each row of `series` describes one data series.
! An empty entry leaves that part of the legend out.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/SetLegend_test_1.F90)
!
! See also: [[PLPlot_:Plot2D]]

INTERFACE
  MODULE SUBROUTINE plot_SetLegend(obj, corner, series, lineWidths, &
                                   pointScales, pointCounts, ncol)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), INTENT(IN) :: corner
  !! corner of the plot area that holds the legend,
  !! for example `"upper left"`
    CHARACTER(*), INTENT(IN) :: series(:, :)
  !! one row per data series, with seven columns:
  !! `name`, `textColor`, `lineStyle`, `lineColor`, `pointStyle`,
  !! `pointColor` and `boxColor`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lineWidths(:)
  !! line width of each series
    REAL(DFP), OPTIONAL, INTENT(IN) :: pointScales(:)
  !! marker size of each series
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: pointCounts(:)
  !! number of markers drawn for each series
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ncol
  !! number of columns of the legend
  END SUBROUTINE plot_SetLegend
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the output device, file name and look of the figures.
!
! Sets the options that apply to the figures drawn afterwards.
! All arguments except `obj` are optional.
!
! Examples
!
! - [test 1](|classes|PLPlot/examples/Set_test_1.F90)
!
! See also: [[PLPlot_:Figure]], [[PLPlot_:Show]]

INTERFACE
  MODULE SUBROUTINE plot_Set(obj, device, fileName, fontScaling, &
               isWhiteOnBlack, isTransparent, colormap, figSize, isFileFamily)
    CLASS(PLPlot_), INTENT(INOUT) :: obj
  !! plot object
    CHARACTER(*), OPTIONAL, INTENT(IN) :: device
  !! output device, for example `"qtwidget"`, `"svgqt"`, `"pngqt"`
  !! or `"svg"`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: fileName
  !! name of the file or files to write
  !! PLplot puts the figure number in place of `%n`
    REAL(DFP), OPTIONAL, INTENT(IN) :: fontScaling
  !! font scaling relative to the default value
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isWhiteOnBlack
  !! if true, the default foreground is white and the background black
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTransparent
  !! if true, use a transparent background
    CHARACTER(*), OPTIONAL, INTENT(IN) :: colormap
  !! name of the colormap
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: figSize(:)
  !! size of the figures in pixels, width then height
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFileFamily
  !! if true, write each figure to its own file of a file family
  END SUBROUTINE plot_Set
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PLPlot_Class
#endif
