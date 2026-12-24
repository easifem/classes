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

SUBMODULE(GnuPlot_Class) ConstructorMethods
USE BaseMethod, ONLY: Display
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
LOGICAL(LGT) :: isStyle, isPaper

IF (obj%pltfile%IsOpen()) RETURN

isStyle = obj%opts%style%isActive
IF (isStyle) CALL Help_FillStyleText(obj)
! The preset gives the terminal, unless the user has set one
isPaper = isStyle .AND. obj%opts%useDefaultTerm

obj%isInitiated = .TRUE.

IF (obj%opts%showAnimation) THEN
  obj%opts%frameIndex = obj%opts%frameIndex + 1
END IF

CALL obj%pltfile%Initiate(filename=obj%opts%filename//".plt", &
                          status="REPLACE")
CALL obj%pltfile%OPEN()

CALL Help_WriteSignature(obj%pltfile)

IF (isPaper) THEN
  CALL Help_WritePaperTerm(obj)
ELSE
  CALL Help_WriteTerm(obj)
  CALL Help_WriteOutput(obj)
END IF

IF (isStyle) THEN
  CALL Help_WriteStyle(obj)
  IF (obj%opts%style%isColorMap) CALL Help_WriteColorMap(obj)
ELSE IF (obj%opts%useDefaultPreset) THEN
  CALL Help_WriteDefaultPreset(obj%pltfile)
END IF

IF (obj%opts%setMultiplot) THEN
  IF (isStyle) THEN
    CALL Help_WritePaperMultiPlot(obj)
  ELSE
    CALL Help_WriteMultiPlotConfig( &
      obj%pltfile, obj%opts%multiplotDims(1), obj%opts%multiplotDims(2))
  END IF
END IF

IF (obj%opts%runAfterWrite .AND. &
    LEN(obj%opts%commandline%chars()) .EQ. 0) THEN
  obj%opts%commandline = defaultOpt%commandline
END IF

END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

! TODO: fix mismatch of subroutine name
MODULE PROCEDURE obj_Deallocate
LOGICAL(LGT) :: finished, isok
CHARACTER(:), ALLOCATABLE :: commandline

IF (.NOT. obj%isInitiated) RETURN

IF (obj%opts%showAnimation) THEN
  CALL obj%pltfile%WRITE("pause "//tostring(obj%opts%pauseSeconds))
  RETURN
END IF

IF (obj%opts%setMultiplot) THEN
  CALL CheckMultiPlot(obj, finished)
  IF (.NOT. finished) RETURN
END IF

commandline = obj%opts%commandline%chars()

IF (obj%opts%pauseAfterDraw) THEN
  CALL obj%pltfile%WriteBlank()
  CALL obj%pltfile%WRITE("pause mouse keypress")
  CALL obj%pltfile%WRITE("if (exists('MOUSE_CHAR') && MOUSE_CHAR eq 'c' || MOUSE_KEY == -1) {")
  CALL obj%pltfile%WRITE("    print 'Exiting...'")
  CALL obj%pltfile%WRITE("    quit")
  CALL obj%pltfile%WRITE("   } else {")
  call obj%pltfile%WRITE("    print 'Press c or q to quit, any other key to refresh'")
  CALL obj%pltfile%WRITE("   replot")
  CALL obj%pltfile%WRITE("   load '"//obj%opts%filename//".plt'")
  CALL obj%pltfile%WRITE("  }")

  ! The script waits for a key, so the default command does not need
  ! --persist. With it, the window would stay open after the exit.
  isok = commandline .EQ. defaultOpt%commandline
  IF (isok) commandline = "gnuplot"
END IF

IF (obj%pltfile%IsOpen()) THEN
  CALL obj%pltfile%DEALLOCATE()
  obj%opts%showAnimation = .FALSE.
END IF

IF (obj%opts%runAfterWrite) THEN
  CALL execute_command_line(commandline//" " &
                            //obj%opts%filename%chars()//".plt")
END IF

obj%isInitiated = .FALSE.

END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                 Finalize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Finalize
! Empty on purpose: calling DEALLOCATE here would run gnuplot again.
! The finalizer of pltfile closes the script file.
END PROCEDURE obj_Finalize

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display("#GNUPLOT CLASS", msg//" ", unitno)

CALL Display(obj%isInitiated, "isInitiated: ", unitno)
CALL Display(obj%addPlotCount, "addPlotCount: ", unitno)

isok = obj%pltfile%IsOpen()
CALL Display(isok, "script file is open: ", unitno)

CALL obj%opts%Display("opts:", unitno)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_WriteSignature(obj)
  TYPE(TxtFile_), INTENT(INOUT) :: obj

  CALL obj%WRITE("# "//modName//" in EASIFEM")
  CALL obj%WriteBlank()

END SUBROUTINE Help_WriteSignature

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_WriteTerm(obj)
  TYPE(GnuPlot_), INTENT(INOUT) :: obj

  IF (obj%opts%useDefaultTerm) THEN
    CALL obj%pltfile%WRITE("set term "//defaultOpt%termType//" size " &
                           //tostring(defaultOpt%termSize(1))//"," &
                           //tostring(defaultOpt%termSize(2)) &
                           //" enhanced font "// &
                           '"'//defaultOpt%termFont//','// &
                           tostring(defaultOpt%termFontSize)//'"')
  ELSE
    CALL obj%pltfile%WRITE("set term "//obj%opts%termType//" size " &
                           //tostring(obj%opts%termSize(1))//"," &
                           //tostring(obj%opts%termSize(2)) &
                           //" enhanced font "// &
                           '"'//obj%opts%termFont//','// &
                           tostring(obj%opts%termFontSize)//'"')
  END IF

  CALL obj%pltfile%WriteBlank()

END SUBROUTINE Help_WriteTerm

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_WriteOutput(obj)
  TYPE(GnuPlot_), INTENT(INOUT) :: obj

  IF (obj%opts%output%LEN() .EQ. 0) RETURN

  CALL obj%pltfile%WRITE('set output "'//obj%opts%output//'"')

  CALL obj%pltfile%WriteBlank()

END SUBROUTINE Help_WriteOutput

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_WriteDefaultPreset(obj)
  TYPE(TxtFile_), INTENT(INOUT) :: obj

  ! color definition
  CALL obj%WRITE('# color definitions')
  CALL obj%WRITE('set style line 1 lc rgb "#800000" lt 1 lw 2')
  CALL obj%WRITE('set style line 2 lc rgb "#ff0000" lt 1 lw 2')
  CALL obj%WRITE('set style line 3 lc rgb "#ff4500" lt 1 lw 2')
  CALL obj%WRITE('set style line 4 lc rgb "#ffa500" lt 1 lw 2')
  CALL obj%WRITE('set style line 5 lc rgb "#006400" lt 1 lw 2')
  CALL obj%WRITE('set style line 6 lc rgb "#0000ff" lt 1 lw 2')
  CALL obj%WRITE('set style line 7 lc rgb "#9400d3" lt 1 lw 2')
  CALL obj%WriteBlank()
  ! axes setting
  CALL obj%WRITE('# Axes')
  CALL obj%WRITE('set border linewidth 1.15')
  CALL obj%WRITE('set tics nomirror')
  CALL obj%WriteBlank()

  CALL obj%WRITE('# grid')
  CALL obj%WRITE('# Add light grid to plot')
  CALL obj%WRITE('set style line 102 lc rgb "#d6d7d9" lt 0 lw 1')
  CALL obj%WRITE('set grid back ls 102')
  CALL obj%WriteBlank()
  ! set the plot style
  CALL obj%WRITE('# plot style')
  CALL obj%WRITE('set style data linespoints')
  CALL obj%WriteBlank()

END SUBROUTINE Help_WriteDefaultPreset

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Help_WriteMultiPlotConfig(obj, nrow, ncol)
  TYPE(TxtFile_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: nrow, ncol

  CALL obj%WRITE("set multiplot layout "// &
                 tostring(nrow)//", "//tostring(ncol))

END SUBROUTINE Help_WriteMultiPlotConfig

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Text of a real number with at most four decimals, for example 0.5
FUNCTION Help_Num(val) RESULT(ans)
  REAL(DFP), INTENT(IN) :: val
  CHARACTER(:), ALLOCATABLE :: ans

  CHARACTER(24) :: buffer
  INTEGER(I4B) :: tsize

  WRITE (buffer, "(F20.4)") val
  buffer = ADJUSTL(buffer)

  ! Remove the zeros at the end, and the point if no decimal remains
  tsize = VERIFY(TRIM(buffer), "0", BACK=.TRUE.)
  IF (buffer(tsize:tsize) .EQ. ".") tsize = tsize - 1
  ans = buffer(1:tsize)
END FUNCTION Help_Num

!----------------------------------------------------------------------------
!                                                             Help_GetMargins
!----------------------------------------------------------------------------

! Space around the panels and between them in cm, for a figure preset.
! Panels with separate axes need space for the tick labels and the label.
SUBROUTINE Help_GetMargins(obj, left, right, bottom, top, colGap, rowGap)
  TYPE(GnuPlot_), INTENT(IN) :: obj
  REAL(DFP), INTENT(OUT) :: left, right, bottom, top, colGap, rowGap

  REAL(DFP), PARAMETER :: xLabelSpace = 0.8_DFP, yLabelSpace = 1.0_DFP, &
                          titleSpace = 0.5_DFP, y2Space = 1.2_DFP, &
                          colorBarSpace = 1.6_DFP
  LOGICAL(LGT) :: isok

  left = obj%opts%style%leftMargin
  right = 0.3_DFP
  bottom = 1.2_DFP
  top = 0.3_DFP
  colGap = obj%opts%style%colGap
  rowGap = obj%opts%style%rowGap

  IF (.NOT. obj%opts%style%shareX) rowGap = rowGap + xLabelSpace
  IF (.NOT. obj%opts%style%shareY) colGap = colGap + yLabelSpace

  isok = obj%opts%title%isConfigured
  IF (isok) THEN
    top = top + titleSpace
    rowGap = rowGap + titleSpace
  END IF

  isok = obj%opts%y2axis%label%isConfigured .OR. &
         obj%opts%y2axis%tick%isConfigured
  IF (isok) THEN
    right = right + y2Space
    colGap = colGap + y2Space
  END IF

  isok = obj%opts%style%isColorMap
  IF (isok) THEN
    right = right + colorBarSpace
    colGap = colGap + colorBarSpace
  END IF
END SUBROUTINE Help_GetMargins

!----------------------------------------------------------------------------
!                                                          Help_GetPageHeight
!----------------------------------------------------------------------------

! Height of the figure in cm, for a figure preset
FUNCTION Help_GetPageHeight(obj) RESULT(ans)
  TYPE(GnuPlot_), INTENT(IN) :: obj
  REAL(DFP) :: ans

  REAL(DFP) :: left, right, bottom, top, colGap, rowGap
  INTEGER(I4B) :: nrow

  nrow = 1
  IF (obj%opts%setMultiplot) nrow = obj%opts%multiplotDims(1)

  CALL Help_GetMargins(obj, left, right, bottom, top, colGap, rowGap)
  ans = bottom + top + nrow * obj%opts%style%panelHeight + &
        (nrow - 1) * rowGap
END FUNCTION Help_GetPageHeight

!----------------------------------------------------------------------------
!                                                          Help_FillStyleText
!----------------------------------------------------------------------------

! A new object has the preset "default", but its texts are empty, because
! a string component cannot have a default value. This routine gives them
! the values of the preset.
SUBROUTINE Help_FillStyleText(obj)
  TYPE(GnuPlot_), INTENT(INOUT) :: obj

  ASSOCIATE (style => obj%opts%style)
    IF (style%name%LEN() .EQ. 0) style%name = "default"
    IF (style%fontName%LEN() .EQ. 0) THEN
      style%fontName = TRIM(defaultOpt%styleFont)
    END IF
    IF (style%legendPosition%LEN() .EQ. 0) THEN
      style%legendPosition = TRIM(defaultOpt%legendPosition)
    END IF
    IF (style%panelLabelPosition%LEN() .EQ. 0) THEN
      style%panelLabelPosition = TRIM(defaultOpt%panelLabelPosition)
    END IF
  END ASSOCIATE
END SUBROUTINE Help_FillStyleText

!----------------------------------------------------------------------------
!                                                         Help_WritePaperTerm
!----------------------------------------------------------------------------

! Writes the terminal and the output of a figure preset
SUBROUTINE Help_WritePaperTerm(obj)
  CHARACTER(*), PARAMETER :: myName = "Help_WritePaperTerm()"
  TYPE(GnuPlot_), INTENT(INOUT) :: obj

  REAL(DFP), PARAMETER :: maxHeight = 23.0_DFP
  REAL(DFP) :: height
  LOGICAL(LGT) :: isok

  height = Help_GetPageHeight(obj)

  isok = height .LE. maxHeight
  IF (.NOT. isok) THEN
    CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                        '[WARNING] :: the figure height is '// &
                        Help_Num(height)//' cm, above the 23 cm '// &
                        'limit. Use fewer rows or a smaller panelHeight.')
  END IF

  ! pdfcairo prints a font at 4/3 of its size times fontscale, so 0.75
  ! gives the true size
  CALL obj%pltfile%WRITE("set term pdfcairo size "// &
                         Help_Num(obj%opts%style%width)//"cm,"// &
                         Help_Num(height)//'cm enhanced font "'// &
                         obj%opts%style%fontName%chars()//","// &
                         tostring(obj%opts%style%tickLabelSize)// &
                         '" fontscale 0.75')
  CALL obj%pltfile%WriteBlank()

  isok = obj%opts%output%LEN() .EQ. 0
  IF (isok) THEN
    CALL obj%pltfile%WRITE('set output "'//obj%opts%filename//'.pdf"')
    CALL obj%pltfile%WriteBlank()
  ELSE
    CALL Help_WriteOutput(obj)
  END IF
END SUBROUTINE Help_WritePaperTerm

!----------------------------------------------------------------------------
!                                                             Help_WriteStyle
!----------------------------------------------------------------------------

! Writes the style of a figure preset. WritePlotSetup writes the ticks of
! the axes, because they can differ from panel to panel.
SUBROUTINE Help_WriteStyle(obj)
  TYPE(GnuPlot_), INTENT(INOUT) :: obj

  INTEGER(I4B), PARAMETER :: pointType(GNUPLOT_MAX_CURVE_STYLES) = &
                             [7, 5, 9, 6, 4]
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isMajor, isMinor
  CHARACTER(:), ALLOCATABLE :: astr

  ASSOCIATE (style => obj%opts%style, file => obj%pltfile)

    CALL file%WRITE("# preset "//style%name%chars())

    ! One unit of lw is 0.5 pt in a PDF file.
    ! lt comes before lc, because lt can reset the colour.
    DO ii = 1, GNUPLOT_MAX_CURVE_STYLES
      CALL file%WRITE("set style line "//tostring(ii)//' lt 1 lc rgb "'// &
                      TRIM(style%curveColor(ii))//'" lw '// &
                      Help_Num(2.0_DFP * style%curveWidth(ii))//" dt "// &
                      tostring(style%curveDash(ii))//" pt "// &
                      tostring(pointType(ii))//" ps 0.4")
    END DO
    CALL file%WRITE("set style data lines")
    CALL file%WriteBlank()

    CALL file%WRITE("# axes")
    CALL file%WRITE("set border linewidth 1")
    CALL file%WRITE('set tics scale 0.8,0.4 font ",'// &
                    tostring(style%tickLabelSize)//'"')
    astr = ' font ",'//tostring(style%axisLabelSize)//'"'
    CALL file%WRITE("set xlabel"//astr)
    CALL file%WRITE("set ylabel"//astr)
    CALL file%WRITE("set x2label"//astr)
    CALL file%WRITE("set y2label"//astr)
    CALL file%WriteBlank()

    CALL file%WRITE("# grid")
    isMajor = style%majorGrid
    isMinor = style%minorGrid .AND. style%minorTicks
    IF (isMajor .OR. isMinor) THEN
      astr = "set grid"
      IF (isMajor) astr = astr//" xtics ytics"
      IF (.NOT. isMajor) astr = astr//" noxtics noytics"
      IF (isMinor) astr = astr//" mxtics mytics"
      IF (.NOT. isMinor) astr = astr//" nomxtics nomytics"
      CALL file%WRITE(astr//' back lt 1 lc rgb "#707070" lw 0.6 dt (2,4)'// &
                      ', lt 1 lc rgb "#B8B8B8" lw 0.5 dt (2,6)')
    ELSE
      CALL file%WRITE("unset grid")
    END IF
    ! The colours of a map would hide the ticks and the grid
    IF (style%isColorMap) CALL file%WRITE("set tics front")
    CALL file%WriteBlank()

    CALL file%WRITE("# legend and panel labels")
    IF (style%isColorMap) THEN
      CALL file%WRITE("unset key")
    ELSE
      CALL file%WRITE("set key "//style%legendPosition%chars()// &
                      " reverse Left samplen 2.5 spacing 1.1 opaque "// &
                      'font ",'//tostring(style%legendSize)//'"')
    END IF
    CALL file%WRITE('set style textbox 1 opaque fc "white" noborder '// &
                    "margins 0.6,0.6")
    CALL file%WriteBlank()

  END ASSOCIATE
END SUBROUTINE Help_WriteStyle

!----------------------------------------------------------------------------
!                                                          Help_WriteColorMap
!----------------------------------------------------------------------------

! Writes the colour bar of a colour map preset, and the margins of a figure
! with one panel. A multiplot has its own margins.
SUBROUTINE Help_WriteColorMap(obj)
  TYPE(GnuPlot_), INTENT(INOUT) :: obj

  REAL(DFP), PARAMETER :: barWidth = 0.3_DFP, barGap = 0.25_DFP
  !! in cm
  REAL(DFP) :: left, right, bottom, top, colGap, rowGap, width, height, &
               panelWidth
  INTEGER(I4B) :: ncol

  CALL Help_GetMargins(obj, left, right, bottom, top, colGap, rowGap)
  width = obj%opts%style%width
  height = Help_GetPageHeight(obj)

  ncol = 1
  IF (obj%opts%setMultiplot) ncol = obj%opts%multiplotDims(2)
  panelWidth = (width - left - right - (ncol - 1) * colGap) / ncol

  CALL obj%pltfile%WRITE("# colour map")
  CALL obj%pltfile%WRITE("set autoscale xfix")
  CALL obj%pltfile%WRITE("set autoscale yfix")
  CALL obj%pltfile%WRITE("set colorbox vertical user origin graph "// &
                         Help_Num(1.0_DFP + barGap / panelWidth)// &
                         ", graph 0 size graph "// &
                         Help_Num(barWidth / panelWidth)//", graph 1")

  IF (.NOT. obj%opts%setMultiplot) THEN
    CALL obj%pltfile%WRITE("set lmargin at screen "// &
                           Help_Num(left / width))
    CALL obj%pltfile%WRITE("set rmargin at screen "// &
                           Help_Num(1.0_DFP - right / width))
    CALL obj%pltfile%WRITE("set bmargin at screen "// &
                           Help_Num(bottom / height))
    CALL obj%pltfile%WRITE("set tmargin at screen "// &
                           Help_Num(1.0_DFP - top / height))
  END IF
  CALL obj%pltfile%WriteBlank()
END SUBROUTINE Help_WriteColorMap

!----------------------------------------------------------------------------
!                                                    Help_WritePaperMultiPlot
!----------------------------------------------------------------------------

! Writes the multiplot layout of a figure preset. Gnuplot wants the
! margins and the gaps as a fraction of the page.
SUBROUTINE Help_WritePaperMultiPlot(obj)
  TYPE(GnuPlot_), INTENT(INOUT) :: obj

  REAL(DFP) :: left, right, bottom, top, colGap, rowGap, width, height

  CALL Help_GetMargins(obj, left, right, bottom, top, colGap, rowGap)
  width = obj%opts%style%width
  height = Help_GetPageHeight(obj)

  CALL obj%pltfile%WRITE( &
    "set multiplot layout "//tostring(obj%opts%multiplotDims(1))//", "// &
    tostring(obj%opts%multiplotDims(2))//" margins screen "// &
    Help_Num(left / width)//","// &
    Help_Num(1.0_DFP - right / width)//","// &
    Help_Num(bottom / height)//","// &
    Help_Num(1.0_DFP - top / height)//" spacing screen "// &
    Help_Num(colGap / width)//","//Help_Num(rowGap / height))
END SUBROUTINE Help_WritePaperMultiPlot

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE CheckMultiPlot(obj, finished)
  CLASS(GnuPlot_), INTENT(inout) :: obj
  LOGICAL(LGT), INTENT(out) :: finished
  INTEGER(I4B) :: ntotal, ncurrent

  ncurrent = obj%opts%multiplotIndex
  ntotal = obj%opts%multiplotDims(1) * obj%opts%multiplotDims(2) - 1
  finished = ncurrent .GT. ntotal

  IF (.NOT. finished) THEN
    obj%opts%multiplotIndex = obj%opts%multiplotIndex + 1
    RETURN
  END IF

  CALL obj%pltfile%WRITE("unset multiplot")
  obj%opts%setMultiplot = .FALSE.

END SUBROUTINE CheckMultiPlot

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods
