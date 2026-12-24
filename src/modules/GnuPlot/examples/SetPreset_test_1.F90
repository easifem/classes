!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Testing the figure presets of GnuPlot_
!
! The tests check the lines of the script for:
!
! - one plot with paper_graph_1: size, fonts, ticks, grid and curve styles,
! - the width of the other presets, and the presets "default" and "none",
! - a new object, which has the preset "default",
! - an unknown preset name, in a debug build,
! - multiplot with shared axes: height, gaps and panel labels,
! - multiplot with separate axes,
! - the line specifications that the user gives,
! - the second y axis,
! - the toml keys, and the values that a missing key keeps.
!
! The program writes its own toml file. It does not run gnuplot.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
#endif
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_preset"
CHARACTER(*), PARAMETER :: plt = fname//".plt"
CHARACTER(*), PARAMETER :: tomlName = "gp_preset.toml"
CHARACTER(*), PARAMETER :: termFont = &
             ' enhanced font "Times New Roman,8" fontscale 0.75'
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 1.0_DFP, 4.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: one plot with paper_graph_1
BLOCK
  TYPE(GnuPlot_) :: obj

  CALL Start(obj, "paper_graph_1")
  CALL obj%SetXLabel("Time (s)")
  CALL obj%plot(x1=x, y1=y, x2=x, y2=y, ls2="w l title 'b'")

  CALL OK(CountLine("set term pdfcairo size 9cm,6.5cm"//termFont) .EQ. 1, &
          "single: size and font")
  CALL OK(CountLine('set output "'//fname//'.pdf"') .EQ. 1, &
          "single: output has the name of the script")
  CALL OK(CountText('set xlabel "Time (s)" font ",10"') .EQ. 1, &
          "single: axis label has 10 points")
  CALL OK(CountText('font ",8"') .EQ. 2, &
          "single: tick labels and legend have 8 points")
  CALL OK(CountLine("set xtics mirror") .EQ. 1, "single: x ticks mirror")
  CALL OK(CountLine("set ytics mirror") .EQ. 1, "single: y ticks mirror")
  CALL OK(CountLine("set mxtics") .EQ. 1, "single: minor x ticks")
  CALL OK(CountText("set grid xtics ytics mxtics mytics") .EQ. 1, &
          "single: major and minor grid")
  CALL OK(CountText("reverse Left") .EQ. 1, "single: symbol comes first")
  CALL OK(CountText('set style line 1 lt 1 lc rgb "#0072B2" lw 2 dt 1') &
          .EQ. 1, "single: style of curve 1")
  CALL OK(CountText('set style line 2 lt 1 lc rgb "#D55E00" lw 2 dt 2') &
          .EQ. 1, "single: style of curve 2")
  CALL OK(CountText("# color definitions") .EQ. 0, &
          "single: no default preset")
  CALL OK(CountText('plot "-" ls 1') .EQ. 1, "single: curve 1 has style 1")
  CALL OK(CountText("w l ls 2 title 'b'") .EQ. 1, &
          "single: curve 2 has style 2")
  CALL OK(CountText("set label 1000") .EQ. 0, "single: no panel label")
END BLOCK

! Test 2: the other names
BLOCK
  TYPE(GnuPlot_) :: obj

  CALL Start(obj, "PAPER_GRAPH_2")
  CALL obj%plot(x1=x, y1=y)
  CALL OK(CountText("size 14cm,6.5cm") .EQ. 1, "paper_graph_2: size")

  CALL Start(obj, "paper_graph_3")
  CALL obj%plot(x1=x, y1=y)
  CALL OK(CountText("size 19cm,6.5cm") .EQ. 1, "paper_graph_3: size")

  CALL obj%SetPreset("default")
  CALL obj%plot(x1=x, y1=y)
  CALL OK(CountText("size 9cm,6.5cm") .EQ. 1, "default: size")
  CALL OK(CountText("# preset default") .EQ. 1, "default: style")

  CALL obj%SetPreset("none")
  CALL obj%plot(x1=x, y1=y)
  CALL OK(CountText("pdfcairo") .EQ. 0, "none: no preset terminal")
  CALL OK(CountText("# color definitions") .EQ. 1, &
          "none: the old default style is back")
END BLOCK

! A new object has the preset "default", without a call to SetPreset
BLOCK
  TYPE(GnuPlot_) :: obj

  CALL obj%SetFilename(fname)
  CALL obj%SetCommandLine("")
  CALL obj%plot(x1=x, y1=y, ls1="w l")
  CALL OK(CountText("size 9cm,6.5cm") .EQ. 1, "new object: size")
  CALL OK(CountText("# preset default") .EQ. 1, "new object: style")
  CALL OK(CountText('font "Times New Roman,8"') .EQ. 1, &
          "new object: font")
  CALL OK(CountText("set key top right") .EQ. 1, "new object: legend")
  CALL OK(CountLine('plot "-" w l ls 1') .EQ. 1, &
          "new object: curve style 1")
END BLOCK

#ifdef DEBUG_VER
! An unknown name raises one error and keeps the preset
BLOCK
  TYPE(GnuPlot_) :: obj
  INTEGER(I4B) :: nerror

  CALL Start(obj, "paper_graph_2")
  nerror = e%GetCounter(EXCEPTION_ERROR)
  CALL e%SetStopOnError(math%no)
  CALL obj%SetPreset("paper_graph_9")
  CALL e%SetStopOnError(math%yes)
  nerror = e%GetCounter(EXCEPTION_ERROR) - nerror
  CALL OK(nerror .EQ. 1, "unknown name: one error")
  CALL OK(obj%opts%style%name .EQ. "paper_graph_2", &
          "unknown name: the preset does not change")
END BLOCK
#endif

! Test 3: three rows that share the x axis
BLOCK
  TYPE(GnuPlot_) :: obj
  INTEGER(I4B) :: ii

  CALL Start(obj, "paper_graph_3")
  CALL obj%SetXLabel("Time (s)")
  CALL obj%SetYLabel("u (m)")
  CALL obj%multiplot([3, 1], shareX=.TRUE.)
  DO ii = 1, 3
    IF (ii .EQ. 2) CALL obj%SetPanelLabel("z = 10 m")
    CALL obj%plot(x1=x, y1=y)
  END DO

  ! 1.5 + 3 * 5 + 2 * 0.5 cm
  CALL OK(CountText("size 19cm,17.5cm") .EQ. 1, "shareX: height")
  CALL OK(CountText("set multiplot layout 3, 1 margins screen ") .EQ. 1, &
          "shareX: layout")
  CALL OK(CountLine('set format x ""') .EQ. 2, &
          "shareX: two rows hide the numbers")
  CALL OK(CountLine('set xlabel ""') .EQ. 2, &
          "shareX: two rows hide the label")
  CALL OK(CountLine('set format y ""') .EQ. 0, &
          "shareX: all rows have y numbers")
  CALL OK(CountText('set label 1000 "(a)" at') .EQ. 1, "shareX: panel a")
  CALL OK(CountText('set label 1000 "(b) z = 10 m" at') .EQ. 1, &
          "shareX: panel b with text")
  CALL OK(CountText('set label 1000 "(c)" at') .EQ. 1, &
          "shareX: the text is for one panel only")
  CALL OK(CountText(':Bold,8" front boxed') .EQ. 3, &
          "shareX: labels are bold in a box")
  CALL OK(CountText("at graph 0,1 left offset character 1,-1.2") .EQ. 3, &
          "shareX: labels are at the top left")
END BLOCK

! Test 4: a grid with separate axes, then with shared axes
BLOCK
  TYPE(GnuPlot_) :: obj
  INTEGER(I4B) :: ii

  CALL Start(obj, "paper_graph_3")
  CALL obj%multiplot([2, 2])
  DO ii = 1, 4
    CALL obj%plot(x1=x, y1=y)
  END DO
  ! 1.5 + 2 * 5 + 0.5 + 0.8 cm
  CALL OK(CountText("size 19cm,12.8cm") .EQ. 1, "separate: height")
  CALL OK(CountText('set format x ""') .EQ. 0, "separate: x numbers")
  CALL OK(CountText('set label 1000 "(d)" at') .EQ. 1, "separate: panel d")

  obj%opts%style%panelLabelPosition = "bottom right"
  CALL obj%multiplot([2, 2], shareX=.TRUE., shareY=.TRUE.)
  DO ii = 1, 4
    CALL obj%plot(x1=x, y1=y)
  END DO
  CALL OK(CountText("size 19cm,12cm") .EQ. 1, "shared: height")
  CALL OK(CountLine('set format x ""') .EQ. 2, "shared: first row")
  CALL OK(CountLine('set format y ""') .EQ. 2, "shared: second column")
  CALL OK(CountText("at graph 1,0 right offset character -1,1.2") .EQ. 4, &
          "shared: labels are at the bottom right")
END BLOCK

! Test 5: line specifications of the user
BLOCK
  TYPE(GnuPlot_) :: obj

  CALL Start(obj, "paper_graph_1")
  CALL obj%plot(x1=x, y1=y, ls1="w lp title 'lw a' lw 3", &
                x2=x, y2=y, ls2="w l ls 7", &
                x3=x, y3=y, ls3="w labels", &
                x4=x, y4=y, ls4="notitle")
  CALL OK(CountText("w lp title 'lw a' ls 1 lw 3") .EQ. 1, &
          "lspec: the style goes before lw")
  CALL OK(CountText("w l ls 7") .EQ. 1, "lspec: ls of the user stays")
  CALL OK(CountText("w labels ls") .EQ. 0, "lspec: no style for labels")
  CALL OK(CountText("notitle ls 4") .EQ. 1, "lspec: curve 4")
END BLOCK

! Test 6: second y axis, and a component that the program changes
BLOCK
  TYPE(GnuPlot_) :: obj

  CALL Start(obj, "paper_graph_1")
  obj%opts%style%panelHeight = 2.5_DFP
  CALL obj%SetY2Label("strain")
  CALL obj%plot(x1=x, y1=y, x2=x, y2=y, axes2="x1y2")
  CALL OK(CountText("size 9cm,4cm") .EQ. 1, "y2: panelHeight")
  CALL OK(CountLine("set ytics nomirror") .EQ. 1, "y2: no mirror")
  CALL OK(CountLine("set y2tics") .EQ. 1, "y2: own ticks")
  CALL OK(CountLine("set xtics mirror") .EQ. 1, "y2: x ticks mirror")
END BLOCK

! Test 7: terminal of the user
BLOCK
  TYPE(GnuPlot_) :: obj

  CALL Start(obj, "paper_graph_1")
  CALL obj%SetTerm(termType="svg")
  CALL obj%plot(x1=x, y1=y)
  CALL OK(CountText("set term svg size 640,480") .EQ. 1, &
          "terminal of the user stays")
  CALL OK(CountText("pdfcairo") .EQ. 0, "no preset terminal")
END BLOCK

! Test 8: toml
BLOCK
  TYPE(GnuPlot_) :: obj

  CALL WriteToml()
  CALL obj%ImportFromToml(tomlName="plot", filename=tomlName)

  ASSOCIATE (style => obj%opts%style)
    CALL OK(style%isActive, "toml: preset is active")
    CALL OK(ABS(style%width - 19.0_DFP) .LT. tol, &
            "toml: missing width keeps the preset")
    CALL OK(ABS(style%panelHeight - 3.0_DFP) .LT. tol, &
            "toml: panelHeight, an integer in the file")
    CALL OK(style%axisLabelSize .EQ. 9, "toml: axisLabel")
    CALL OK(style%tickLabelSize .EQ. 8, &
            "toml: missing tickLabel keeps the preset")
    CALL OK(style%fontName%chars() .EQ. "Times New Roman", &
            "toml: missing font name keeps the preset")
    CALL OK(style%majorGrid, "toml: missing major keeps the preset")
    CALL OK(.NOT. style%minorGrid, "toml: minor grid")
    CALL OK(.NOT. style%mirrorTicks, "toml: mirror")
    CALL OK(style%minorTicks, "toml: missing minor keeps the preset")
    CALL OK(ABS(style%curveWidth(1) - 0.7_DFP) .LT. tol, &
            "toml: lineWidth of curve 1")
    CALL OK(ABS(style%curveWidth(2) - 1.0_DFP) .LT. tol, &
            "toml: missing lineWidth keeps the preset")
    CALL OK(style%curveColor(1) .EQ. "#0072B2", &
            "toml: missing color keeps the preset")
    CALL OK(style%curveColor(2) .EQ. "#112233", "toml: color of curve 2")
    CALL OK(style%panelLabelPosition%chars() .EQ. "top right", &
            "toml: position of the panel label")
  END ASSOCIATE

  CALL obj%plot(x1=x, y1=y, x2=x, y2=y, ls2="title 'mine'")
  CALL OK(CountText("size 19cm,4.5cm") .EQ. 1, "toml: size in the script")
  CALL OK(CountText("set key bottom left reverse") .EQ. 1, &
          "toml: legend position")
  CALL OK(CountText("nomxtics nomytics") .EQ. 1, "toml: grid line")
  CALL OK(CountText('ls 1 title "Surface"') .EQ. 1, &
          "toml: title of curve 1")
  CALL OK(CountText("title 'mine' ls 2") .EQ. 1, &
          "toml: title of the program wins")
  CALL OK(CountText("set style data linespoints") .EQ. 0, &
          "toml: plotOpts keeps the data style of the preset")
END BLOCK

CONTAINS

!> Selects a preset. The script file is written, but gnuplot does not run
SUBROUTINE Start(obj, name)
  TYPE(GnuPlot_), INTENT(INOUT) :: obj
  CHARACTER(*), INTENT(IN) :: name

  CALL obj%Reset()
  CALL obj%SetFilename(fname)
  CALL obj%SetCommandLine("")
  CALL obj%SetPreset(name)
END SUBROUTINE Start

!> Writes the toml file of test 8
SUBROUTINE WriteToml()
  INTEGER(I4B) :: unitno

  OPEN (NEWUNIT=unitno, FILE=tomlName, STATUS="REPLACE", ACTION="WRITE")
  WRITE (unitno, "(A)") "[plot]"
  WRITE (unitno, "(A)") 'preset = "paper_graph_3"'
  WRITE (unitno, "(A)") 'filename = "'//fname//'"'
  WRITE (unitno, "(A)") "runAfterWrite = false"
  WRITE (unitno, "(A)") "[plot.size]"
  WRITE (unitno, "(A)") "panelHeight = 3"
  WRITE (unitno, "(A)") "[plot.font]"
  WRITE (unitno, "(A)") "axisLabel = 9"
  WRITE (unitno, "(A)") "[plot.grid]"
  WRITE (unitno, "(A)") "minor = false"
  WRITE (unitno, "(A)") "[plot.ticks]"
  WRITE (unitno, "(A)") "mirror = false"
  WRITE (unitno, "(A)") "[plot.legend]"
  WRITE (unitno, "(A)") 'position = "bottom left"'
  WRITE (unitno, "(A)") "[plot.panel]"
  WRITE (unitno, "(A)") 'labelPosition = "top right"'
  WRITE (unitno, "(A)") "[plot.plotOpts]"
  WRITE (unitno, "(A)") 'dataScale = ["1.0"]'
  WRITE (unitno, "(A)") "[[plot.curve]]"
  WRITE (unitno, "(A)") 'title = "Surface"'
  WRITE (unitno, "(A)") "lineWidth = 0.7"
  WRITE (unitno, "(A)") "[[plot.curve]]"
  WRITE (unitno, "(A)") 'title = "Base"'
  WRITE (unitno, "(A)") 'color = "#112233"'
  CLOSE (unitno)
END SUBROUTINE WriteToml

!> Number of lines of the script that contain text
FUNCTION CountText(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans

  ans = CountHelper(text, isWhole=.FALSE.)
END FUNCTION CountText

!> Number of lines of the script equal to text
FUNCTION CountLine(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans

  ans = CountHelper(text, isWhole=.TRUE.)
END FUNCTION CountLine

FUNCTION CountHelper(text, isWhole) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT), INTENT(IN) :: isWhole
  INTEGER(I4B) :: ans
  CHARACTER(1024) :: line
  INTEGER(I4B) :: unitno, ios
  LOGICAL(LGT) :: isok

  ans = 0
  OPEN (NEWUNIT=unitno, FILE=plt, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    isok = INDEX(line, text) .GT. 0
    IF (isWhole) isok = TRIM(ADJUSTL(line)) .EQ. text
    IF (isok) ans = ans + 1
  END DO
  CLOSE (unitno)
END FUNCTION CountHelper

END PROGRAM main
