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

SUBMODULE(Gnuplot_Class) UtilityMethods
USE InputUtility, ONLY: Input
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_GetAxesSetting(axes, axesStatement)
  CHARACTER(*), PARAMETER :: myName = "Help_GetAxesSetting"
  CHARACTER(*), INTENT(IN) :: axes
  TYPE(string), INTENT(OUT) :: axesStatement
  CHARACTER(*), PARAMETER :: prefix = ' axes '
  LOGICAL(LGT) :: isok

  axesStatement = ""

  isok = LEN(axes) .GT. 0
  IF (.NOT. isok) RETURN

  SELECT CASE (LowerCase(TRIM(ADJUSTL(axes))))
  CASE ('x1y1')
    axesStatement = prefix//'x1y1'
  CASE ('x1y2')
    axesStatement = prefix//'x1y2'
  CASE ('x2y1')
    axesStatement = prefix//'x2y1'
  CASE ('x2y2')
    axesStatement = prefix//'x2y2'
  CASE default
    CALL e%raiseWarning(modName//'::'//myName//' - '// &
      & '[INTERNAL ERROR] :: wrong axes set is sent. &
      &    axes set can be on of: x1y1, x1y2, x2y1, x2y2')
  END SELECT

END SUBROUTINE Help_GetAxesSetting

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_GetUsingStatement(obj, usingStatement)
  TYPE(GnuPlotPlotOpts_), INTENT(INOUT) :: obj
  TYPE(String), INTENT(INOUT) :: usingStatement

  IF (.NOT. obj%scaleData) RETURN

  usingStatement = " using "
  usingStatement = usingStatement//"($1*"// &
                   obj%dataScale(1)//"):"
  usingStatement = usingStatement//"($2*"// &
                   obj%dataScale(2)//") "

END SUBROUTINE Help_GetUsingStatement

!----------------------------------------------------------------------------
!                                                         obj_SetPlotCommand
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetPlotCommand
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetPlotCommand()"
#endif
TYPE(String) :: dataBlock0, lspec0, &
                usingStatement, axesStatement

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

axesStatement = ""
IF (PRESENT(axes)) CALL Help_GetAxesSetting(axes, axesStatement)

usingStatement = " "
CALL Help_GetUsingStatement(obj%opts%plotOpts, usingStatement)

dataBlock0 = Input(default='"-"', option=dataBlockName)

lspec0 = Input(default="", option=lspec)
IF (obj%opts%style%isActive) CALL Help_AddCurveStyle(obj, order, lspec0)

CALL Help_ExpandPlotCommand(obj%plotCommand, order)

SELECT CASE (order)
CASE (1)

  obj%plotCommand(1) = 'plot '//dataBlock0//usingStatement// &
                       lspec0//axesStatement

CASE DEFAULT

  obj%plotCommand(order) = ', '//dataBlock0//usingStatement// &
                           lspec0//axesStatement

END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetPlotCommand

!----------------------------------------------------------------------------
!                                                          Help_AddCurveStyle
!----------------------------------------------------------------------------

! Adds the curve style and the title of the preset to the line
! specification of curve number order.
!
! Gnuplot wants all line properties together. So the text "ls N" goes
! before the first property, such as lw, or else after the style of with,
! or else at the end.
SUBROUTINE Help_AddCurveStyle(obj, order, lspec)
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_AddCurveStyle()"
#endif
  CLASS(GnuPlot_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(String), INTENT(INOUT) :: lspec

  CHARACTER(:), ALLOCATABLE :: text, word, lsText
  CHARACTER(1) :: quote
  INTEGER(I4B) :: ii, first, tsize, styleId, propertyPos, withPos
  LOGICAL(LGT) :: isWith, hasStyle, hasTitle, isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  text = lspec%chars()
  tsize = LEN(text)
  styleId = MOD(order - 1, GNUPLOT_MAX_CURVE_STYLES) + 1
  lsText = "ls "//tostring(styleId)

  ! plot2 and plot3 pass notitle when the user gives no specification
  isok = LEN(obj%opts%style%curveTitle(styleId)%chars()) .GT. 0 .AND. &
         order .LE. GNUPLOT_MAX_CURVE_STYLES
  IF (isok .AND. text .EQ. "notitle") THEN
    text = ""
    tsize = 0
  END IF

  propertyPos = 0
  withPos = 0
  isWith = .FALSE.
  hasStyle = .FALSE.
  hasTitle = .FALSE.

  ! Read the words that are not in quotes
  ii = 1
  DO WHILE (ii .LE. tsize)
    quote = text(ii:ii)

    IF (quote .EQ. " ") THEN
      ii = ii + 1
      CYCLE
    END IF

    IF (quote .EQ. '"' .OR. quote .EQ. "'") THEN
      ii = ii + 1
      DO WHILE (ii .LE. tsize)
        IF (text(ii:ii) .EQ. quote) EXIT
        ii = ii + 1
      END DO
      ii = ii + 1
      CYCLE
    END IF

    first = ii
    DO WHILE (ii .LE. tsize)
      IF (SCAN(text(ii:ii), " '"//'"') .GT. 0) EXIT
      ii = ii + 1
    END DO
    word = text(first:ii - 1)

    IF (isWith) THEN
      isWith = .FALSE.
      withPos = ii - 1
      SELECT CASE (word)
      CASE ("l", "lines", "p", "points", "lp", "linespoints", "i", &
            "impulses", "steps", "fsteps", "histeps", "boxes", &
            "errorbars", "xerrorbars", "yerrorbars")
      CASE DEFAULT
        ! Other styles, such as labels, can refuse a line style
        hasStyle = .TRUE.
      END SELECT
      CYCLE
    END IF

    SELECT CASE (word)
    CASE ("w", "with")
      isWith = .TRUE.
    CASE ("ls", "linestyle", "lt", "linetype")
      hasStyle = .TRUE.
    CASE ("t", "title", "notitle")
      hasTitle = .TRUE.
    CASE ("lw", "linewidth", "lc", "linecolor", "dt", "dashtype", "pt", &
          "pointtype", "ps", "pointsize", "pi", "pointinterval")
      IF (propertyPos .EQ. 0) propertyPos = first
    END SELECT
  END DO

  IF (.NOT. hasStyle) THEN
    IF (propertyPos .GT. 0) THEN
      text = text(1:propertyPos - 1)//lsText//" "//text(propertyPos:)
    ELSE IF (withPos .GT. 0) THEN
      text = text(1:withPos)//" "//lsText//text(withPos + 1:)
    ELSE IF (tsize .GT. 0) THEN
      text = text//" "//lsText
    ELSE
      text = lsText
    END IF
  END IF

  IF (isok .AND. .NOT. hasTitle) &
    text = text//' title "'//obj%opts%style%curveTitle(styleId)%chars()//'"'

  lspec = text

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_AddCurveStyle

!----------------------------------------------------------------------------
!                                                      Help_ExpandPlotCommand
!----------------------------------------------------------------------------

! Makes plotCommand large enough for the index order and keeps its texts.
! The size at least doubles, so that the cost stays low for many curves.
SUBROUTINE Help_ExpandPlotCommand(plotCommand, order)
  TYPE(String), ALLOCATABLE, INTENT(INOUT) :: plotCommand(:)
  INTEGER(I4B), INTENT(IN) :: order

  TYPE(String), ALLOCATABLE :: temp(:)
  INTEGER(I4B) :: ii, oldSize, newSize

  oldSize = 0
  IF (ALLOCATED(plotCommand)) oldSize = SIZE(plotCommand)
  IF (order .LE. oldSize) RETURN

  newSize = MAX(order, 2 * oldSize, defaultOpt%maxNumberPlots)
  ALLOCATE (temp(newSize))

  DO ii = 1, oldSize
    temp(ii) = plotCommand(ii)
  END DO

  CALL MOVE_ALLOC(temp, plotCommand)
END SUBROUTINE Help_ExpandPlotCommand

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WritePlotSetup
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WritePlotSetup()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[START] ')
#endif

!----------------------------------
!               ticks of the preset
!----------------------------------

IF (obj%opts%style%isActive) CALL Help_WritePanelTicks()

!----------------------------------
!                      data style
!----------------------------------

CALL Help_WriteDataStyle()

!----------------------------------
!                         options
!----------------------------------

CALL Help_WriteOptions()

!----------------------------------
!                            title
!----------------------------------

CALL obj%pltfile%WRITE("# title")
CALL Help_WriteLabelSetup(obj%opts%title, isTitle=.TRUE.)

!----------------------------------
!                            labels
!----------------------------------

CALL obj%pltfile%WRITE("# labels")
CALL Help_WriteLabelSetup(obj%opts%xaxis%label, &
                          direction="x", isTitle=.FALSE.)
CALL Help_WriteLabelSetup(obj%opts%yaxis%label, &
                          direction="y", isTitle=.FALSE.)
CALL Help_WriteLabelSetup(obj%opts%zaxis%label, &
                          direction="z", isTitle=.FALSE.)
CALL Help_WriteLabelSetup(obj%opts%x2axis%label, &
                          direction="x2", isTitle=.FALSE.)
CALL Help_WriteLabelSetup(obj%opts%y2axis%label, &
                          direction="y2", isTitle=.FALSE.)
CALL Help_WriteLabelSetup(obj%opts%cbAxis%label, &
                          direction="cb", isTitle=.FALSE.)

!----------------------------------
!                  write Tick Setup
!----------------------------------
CALL obj%pltfile%WRITE("# ticks")
!! primary axes
CALL Help_WriteTickSetup(tick=obj%opts%xaxis%tick, direction="x")
CALL Help_WriteTickSetup(tick=obj%opts%yaxis%tick, direction="y")
CALL Help_WriteTickSetup(tick=obj%opts%zaxis%tick, direction="z")

!! secondary axes
CALL Help_WriteTickSetup(tick=obj%opts%x2axis%tick, direction="x2")
CALL Help_WriteTickSetup(tick=obj%opts%y2axis%tick, direction="y2")

!! colorbar axis
CALL Help_WriteTickSetup(tick=obj%opts%cbAxis%tick, direction="cb")

!! panel of a multiplot
IF (obj%opts%style%isActive .AND. obj%opts%setMultiplot) &
  CALL Help_WritePanel()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[END]')
#endif

CONTAINS

! Ticks of the preset. If the second axis has a label or a scale, the
! opposite side shows the ticks of that axis.
SUBROUTINE Help_WritePanelTicks()

  CALL obj%pltfile%WRITE("# ticks of the preset")
  CALL Help_WriteAxisTicks("x", obj%opts%x2axis)
  CALL Help_WriteAxisTicks("y", obj%opts%y2axis)

  ! The panel before this one can have hidden the numbers
  IF (obj%opts%setMultiplot) THEN
    IF (obj%opts%style%shareX) CALL obj%pltfile%WRITE("set format x")
    IF (obj%opts%style%shareY) CALL obj%pltfile%WRITE("set format y")
  END IF
  CALL obj%pltfile%WriteBlank()

END SUBROUTINE Help_WritePanelTicks

SUBROUTINE Help_WriteAxisTicks(name, axis2)
  CHARACTER(*), INTENT(IN) :: name
  TYPE(GnuPlotAxis_), INTENT(IN) :: axis2
  LOGICAL(LGT) :: isAxis2, isMinor

  isAxis2 = axis2%label%isConfigured .OR. axis2%tick%isConfigured
  isMinor = obj%opts%style%minorTicks

  IF (obj%opts%style%mirrorTicks .AND. .NOT. isAxis2) THEN
    CALL obj%pltfile%WRITE("set "//name//"tics mirror")
  ELSE
    CALL obj%pltfile%WRITE("set "//name//"tics nomirror")
  END IF
  IF (isMinor) CALL obj%pltfile%WRITE("set m"//name//"tics")
  IF (.NOT. isMinor) CALL obj%pltfile%WRITE("unset m"//name//"tics")

  IF (isAxis2) THEN
    CALL obj%pltfile%WRITE("set "//name//"2tics")
    IF (isMinor) CALL obj%pltfile%WRITE("set m"//name//"2tics")
  ELSE
    CALL obj%pltfile%WRITE("unset "//name//"2tics")
  END IF

END SUBROUTINE Help_WriteAxisTicks

! Hides the shared axes inside the figure and writes the panel label
SUBROUTINE Help_WritePanel()
  INTEGER(I4B) :: ncol, nrow, irow, icol, id
  CHARACTER(:), ALLOCATABLE :: text, place, corner

  nrow = obj%opts%multiplotDims(1)
  ncol = obj%opts%multiplotDims(2)
  id = obj%opts%multiplotIndex
  irow = (id - 1) / ncol + 1
  icol = MOD(id - 1, ncol) + 1

  CALL obj%pltfile%WRITE("# panel")

  IF (obj%opts%style%shareX .AND. irow .LT. nrow) THEN
    CALL obj%pltfile%WRITE('set format x ""')
    CALL obj%pltfile%WRITE('set xlabel ""')
  END IF

  IF (obj%opts%style%shareY .AND. icol .GT. 1) THEN
    CALL obj%pltfile%WRITE('set format y ""')
    CALL obj%pltfile%WRITE('set ylabel ""')
  END IF

  IF (nrow * ncol .GT. 1) THEN
    IF (id .LE. 26) THEN
      text = "("//ACHAR(IACHAR("a") + id - 1)//")"
    ELSE
      text = "("//tostring(id)//")"
    END IF
    IF (obj%opts%style%panelText%LEN() .GT. 0) &
      text = text//" "//obj%opts%style%panelText%chars()

    corner = LowerCase(obj%opts%style%panelLabelPosition%chars())
    IF (INDEX(corner, "right") .GT. 0) THEN
      place = "1,"
      IF (INDEX(corner, "bottom") .GT. 0) place = place//"0 right offset "
      IF (INDEX(corner, "bottom") .EQ. 0) place = place//"1 right offset "
      place = place//"character -1,"
    ELSE
      place = "0,"
      IF (INDEX(corner, "bottom") .GT. 0) place = place//"0 left offset "
      IF (INDEX(corner, "bottom") .EQ. 0) place = place//"1 left offset "
      place = place//"character 1,"
    END IF
    IF (INDEX(corner, "bottom") .GT. 0) place = place//"1.2"
    IF (INDEX(corner, "bottom") .EQ. 0) place = place//"-1.2"

    CALL obj%pltfile%WRITE( &
      'set label 1000 "'//text//'" at graph '//place//' font "'// &
      obj%opts%style%fontName%chars()//":Bold,"// &
      tostring(obj%opts%style%panelLabelSize)//'" front boxed bs 1')
  END IF

  obj%opts%style%panelText = ""
  CALL obj%pltfile%WriteBlank()

END SUBROUTINE Help_WritePanel

SUBROUTINE Help_WriteDataStyle()

  IF (obj%opts%plotOpts%datastyle%LEN() .GT. 0) THEN
    CALL obj%pltfile%WRITE("# data style")
    CALL obj%pltfile%WRITE("set style data "//obj%opts%plotOpts%datastyle)
    CALL obj%pltfile%WriteBlank()
  END IF

END SUBROUTINE Help_WriteDataStyle

SUBROUTINE Help_WriteOptions()
  INTEGER(I4B) :: ii

  IF (.NOT. ALLOCATED(obj%opts%options)) RETURN

  CALL obj%pltfile%WRITE("# options")
  DO ii = 1, SIZE(obj%opts%options)
    CALL obj%pltfile%WRITE(obj%opts%options(ii)%chars())
  END DO
  CALL obj%pltfile%WriteBlank()

END SUBROUTINE Help_WriteOptions

SUBROUTINE Help_WriteLabelSetup(label, direction, isTitle)
  TYPE(GnuPlotLabel_), INTENT(IN) :: label
  CHARACTER(*), OPTIONAL, INTENT(IN) :: direction
  LOGICAL(LGT), INTENT(IN) :: isTitle
  CHARACTER(:), ALLOCATABLE :: lblstring

  IF (.NOT. label%isConfigured) RETURN

  lblstring = ''
  IF (isTitle) THEN
    lblstring = 'set title "'//TRIM(label%text)//'"'
  ELSE
    lblstring = "set "//TRIM(direction)//'label "'// &
                TRIM(label%text)//'"'
  END IF

  !! color
  IF (ALLOCATED(label%color)) &
    lblstring = lblstring//' tc "'//TRIM(label%color)//'"'

  !! fontname and size
  IF (obj%opts%style%isActive) THEN
    lblstring = lblstring//Help_GetPresetFont(label, isTitle)
  ELSE IF (ALLOCATED(label%fontname)) THEN
    lblstring = lblstring//' font "'//TRIM(label%fontname)//','
    IF (label%fontsize /= NOT_INITIALIZED) THEN
      lblstring = lblstring//tostring(label%fontsize)//'"'
    ELSE
      lblstring = lblstring//'"'
    END IF
  ELSE ! check if only font size has been given
    IF (label%fontsize /= NOT_INITIALIZED) THEN
      lblstring = lblstring//' font ",'//tostring(label%fontsize)//'"'
    END IF
  END IF

  !! rotation
  IF (label%rotate /= NOT_INITIALIZED) &
    lblstring = lblstring//' rotate by '//tostring(label%rotate)

  !! in a map, gnuplot puts these labels too close to the numbers
  IF (obj%opts%style%isColorMap .AND. PRESENT(direction)) THEN
    IF (direction .EQ. "cb") lblstring = lblstring//" offset 1,0"
    IF (direction .EQ. "y") lblstring = lblstring//" offset -1,0"
  END IF

  IF (obj%pltfile%IsOpen()) CALL obj%pltfile%WRITE(lblstring)
  CALL obj%pltfile%WriteBlank()

END SUBROUTINE Help_WriteLabelSetup

! Font of a label with a preset. The preset gives what the user has not
! given.
FUNCTION Help_GetPresetFont(label, isTitle) RESULT(ans)
  TYPE(GnuPlotLabel_), INTENT(IN) :: label
  LOGICAL(LGT), INTENT(IN) :: isTitle
  CHARACTER(:), ALLOCATABLE :: ans

  INTEGER(I4B) :: fontsize
  CHARACTER(:), ALLOCATABLE :: fontname

  fontname = ""
  IF (ALLOCATED(label%fontname)) fontname = TRIM(label%fontname)

  fontsize = obj%opts%style%axisLabelSize
  IF (isTitle) fontsize = obj%opts%style%tickLabelSize
  IF (label%fontsize .NE. NOT_INITIALIZED) fontsize = label%fontsize

  ans = ' font "'//fontname//","//tostring(fontsize)//'"'
END FUNCTION Help_GetPresetFont

SUBROUTINE Help_WriteTickSetup(tick, direction)
  TYPE(GnuPlotTick_), INTENT(IN) :: tick
  CHARACTER(*), INTENT(IN) :: direction

  IF (.NOT. tick%isConfigured) RETURN

  SELECT CASE (tick%plotscale)
  CASE (1) ! autoscale
    CALL obj%pltfile%WRITE("set autoscale "//TRIM(direction))
    RETURN
  CASE (2) ! log scale
    CALL obj%pltfile%WRITE("set logscale "//TRIM(direction) &
                           //" "//tostring(tick%logbase))
  CASE DEFAULT ! linear scale
  END SELECT

  ! Without limits, gnuplot chooses the range
  IF (tick%hasLims) THEN
    CALL obj%pltfile%WRITE("set "//TRIM(direction)//"range "// &
                           "["//tostring(tick%lims(1))//":" &
                           //tostring(tick%lims(2))//"]")
  END IF
  CALL obj%pltfile%WriteBlank()

END SUBROUTINE Help_WriteTickSetup

END PROCEDURE obj_WritePlotSetup

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteDataBlock_xy
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteDataBlock_xy()"
#endif

INTEGER(I4B) :: ii, ndata
LOGICAL(LGT) :: isBlock

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isBlock = PRESENT(blockName)
IF (isBlock) CALL obj%pltfile%WRITE(blockName//" << EOD")

ndata = SIZE(x)
DO ii = 1, ndata
  CALL obj%pltfile%WRITE([x(ii), y(ii)], orient="ROW")
END DO

IF (isBlock) THEN
  CALL obj%pltfile%WRITE("EOD")
ELSE
  CALL obj%pltfile%WRITE("e")
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteDataBlock_xy

!----------------------------------------------------------------------------
!                                                            color_palettes
!----------------------------------------------------------------------------

MODULE PROCEDURE GetColorPaletteScript
CHARACTER(11) :: strblank
INTEGER(I4B) :: jj
INTEGER(I4B) :: maxcolors

CHARACTER(:), ALLOCATABLE :: pltname
CHARACTER(7) :: palette(17)  ! no palette has more than 17 colors

maxcolors = 8 ! default number of discrete colors
palette = ''

#include "./include/colorPalettes.F90"

! generate the gnuplot palette as a single multiline string
paletteScript = '# Define the '//pltname//' pallete'//NEW_LINE(' ')
paletteScript = paletteScript//'set palette defined ( \'//NEW_LINE(' ')
strblank = '           ' ! pad certain number of paces

DO jj = 1, maxcolors - 1
  paletteScript = paletteScript//strblank//tostring(jj - 1)// &
                  ' "'//palette(jj)//'",\'//NEW_LINE(' ')
END DO

jj = maxcolors
paletteScript = paletteScript//strblank//tostring(jj - 1)// &
                ' "'//palette(jj)//'" )'//NEW_LINE(' ')

END PROCEDURE GetColorPaletteScript

!----------------------------------------------------------------------------
!                                                                 runscript
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RunScript
INTEGER(I4B) :: ii

CALL obj%Initiate()

CALL obj%WritePlotSetup()

DO ii = 1, SIZE(obj%opts%scripts)
  CALL obj%pltfile%WRITE(obj%opts%scripts(ii)%chars())
END DO

CALL obj%DEALLOCATE()

END PROCEDURE obj_RunScript

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE UtilityMethods
