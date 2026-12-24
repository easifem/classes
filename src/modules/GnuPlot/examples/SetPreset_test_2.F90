!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Testing the colour map presets of GnuPlot_ with contour
!
! The tests check the lines of the script for:
!
! - one panel with paper_cmap_1: size, margins, colour bar, palette,
!   contour lines, no grid and no legend,
! - the width of the other presets,
! - the palette and the line style that the user gives,
! - a multiplot with a colour bar in each panel,
! - other presets after a colour map preset,
! - the preset "default": contour draws a colour map, the next plot is a
!   graph again, and surf gets the palette lapaz,
! - the preset "none": contour as before the presets,
! - the toml keys of the palette and of the limits.
!
! The program writes its own toml file. It does not run gnuplot.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_cmap"
CHARACTER(*), PARAMETER :: plt = fname//".plt"
CHARACTER(*), PARAMETER :: tomlName = "gp_cmap.toml"
CHARACTER(*), PARAMETER :: greyLine = &
                           'with lines lc rgb "#404040" lw 0.6'
REAL(DFP), PARAMETER :: x(2) = [0.0_DFP, 1.0_DFP]
REAL(DFP), PARAMETER :: z(2, 2) = RESHAPE( &
                        [0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP], [2, 2])
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: one panel. The panel is 9 - 1.5 - 1.9 = 5.6 cm wide.
BLOCK
  CALL Start("paper_cmap_1")
  CALL obj%SetCBLabel("p (kPa)")
  CALL obj%SetYLabel("z (m)")
  CALL obj%contour(x=x, y=x, z=z)

  CALL OK(CountText("size 9cm,6.5cm") .EQ. 1, "single: size")
  CALL OK(CountLine("set lmargin at screen 0.1667") .EQ. 1, &
          "single: left margin")
  CALL OK(CountLine("set rmargin at screen 0.7889") .EQ. 1, &
          "single: right margin")
  CALL OK(CountLine("set colorbox vertical user origin graph 1.0446"// &
                    ", graph 0 size graph 0.0536, graph 1") .EQ. 1, &
          "single: colour bar")
  CALL OK(CountText('set cblabel "p (kPa)" font ",10" offset 1,0') &
          .EQ. 1, "single: label of the colour bar")
  CALL OK(CountText('set ylabel "z (m)" font ",10" offset -1,0') &
          .EQ. 1, "single: y label")
  CALL OK(CountText("# Define the lapaz") .EQ. 1, "single: palette")
  CALL OK(CountLine("set pm3d border retrace") .EQ. 1, &
          "single: no lines between the cells")
  CALL OK(CountLine("set pm3d interpolate 0,0") .EQ. 1, &
          "single: smooth colours")
  CALL OK(CountLine("set cntrlabel onecolor") .EQ. 1, &
          "single: contour lines have one colour")
  CALL OK(CountLine("splot $xyz "//greyLine) .EQ. 1, &
          "single: grey contour lines")
  CALL OK(CountLine("unset grid") .EQ. 1, "single: grid is off")
  CALL OK(CountText("set grid x") .EQ. 0, "single: no grid lines")
  CALL OK(CountLine("set tics front") .EQ. 1, "single: ticks in front")
  CALL OK(CountLine("unset key") .EQ. 1, "single: no legend")
END BLOCK

! Test 2: the other widths, the palette and the lines of the user
BLOCK
  CALL Start("PAPER_CMAP_2")
  obj%opts%splotOpts%paletteName = "vik"
  CALL obj%contour(x=x, y=x, z=z, lspec="with lines lw 2")
  CALL OK(CountText("size 14cm,6.5cm") .EQ. 1, "paper_cmap_2: size")
  CALL OK(CountText("# Define the vik") .EQ. 1, "option: palette")
  CALL OK(CountLine("splot $xyz with lines lw 2") .EQ. 1, &
          "argument: lspec")

  CALL Start("paper_cmap_3")
  CALL obj%contour(x=x, y=x, z=z, paletteName="roma")
  CALL OK(CountText("size 19cm,6.5cm") .EQ. 1, "paper_cmap_3: size")
  CALL OK(CountText("# Define the roma") .EQ. 1, "argument: palette")
END BLOCK

! Test 3: two columns. The gap is 0.6 + 1 + 1.6 = 3.2 cm, so a panel is
! (19 - 1.5 - 1.9 - 3.2) / 2 = 6.2 cm wide.
BLOCK
  INTEGER(I4B) :: ii

  CALL Start("paper_cmap_3")
  CALL obj%multiplot([1, 2])
  DO ii = 1, 2
    CALL obj%contour(x=x, y=x, z=z)
  END DO
  CALL OK(CountText("margins screen 0.0789,0.9,") .EQ. 1, &
          "multiplot: margins")
  CALL OK(CountText("spacing screen 0.1684,") .EQ. 1, "multiplot: gap")
  CALL OK(CountText("origin graph 1.0403, graph 0 size graph 0.0484") &
          .EQ. 1, "multiplot: colour bar")
  CALL OK(CountText("set lmargin") .EQ. 0, &
          "multiplot: no margins of one panel")
  CALL OK(CountText("splot $xyz") .EQ. 2, "multiplot: two maps")
  CALL OK(CountText('set label 1000 "(b)"') .EQ. 1, &
          "multiplot: panel label")
END BLOCK

! Test 4: another preset after a colour map preset
BLOCK
  CALL Start("paper_cmap_1")
  CALL obj%SetPreset("paper_graph_1")
  CALL OK(obj%opts%splotOpts%paletteName%LEN() .EQ. 0, &
          "paper_graph_1: no palette")
  CALL obj%plot(x1=x, y1=x)
  CALL OK(CountText("colorbox") .EQ. 0, "paper_graph_1: no colour bar")
  CALL OK(CountText("set grid xtics ytics mxtics mytics") .EQ. 1, &
          "paper_graph_1: grid")
  CALL OK(CountText("set key") .EQ. 1, "paper_graph_1: legend")

  CALL obj%SetPreset("paper_cmap_1")
  CALL obj%SetPreset("default")
  CALL obj%contour(x=x, y=x, z=z)
  CALL OK(CountText("size 9cm,") .EQ. 1, "default: width")
  CALL OK(CountText("colorbox") .EQ. 1, "default: contour has a colour bar")
  CALL OK(CountText("cntrlabel onecolor") .EQ. 1, &
          "default: contour lines of one colour")
  CALL OK(CountText("# Define the lapaz") .EQ. 1, "default: palette lapaz")
  CALL OK(CountLine("unset grid") .EQ. 1, "default: contour has no grid")

  CALL obj%plot(x1=x, y1=x)
  CALL OK(CountText("colorbox") .EQ. 0, "default: plot after contour")
  CALL OK(CountText("set grid xtics ytics mxtics mytics") .EQ. 1, &
          "default: grid after contour")

  CALL obj%surf(x=z, lspec="w pm3d")
  CALL OK(CountText("# Define the lapaz") .EQ. 1, "default: surf palette")
  CALL OK(CountLine("set pm3d") .EQ. 0, "default: surf keeps its style")

  CALL obj%SetPreset("none")
  CALL obj%contour(x=x, y=x, z=z)
  CALL OK(CountText("pdfcairo") .EQ. 0, "none: no preset terminal")
  CALL OK(CountText("palette") .EQ. 0, "none: no palette")
  CALL OK(CountText("cntrlabel") .EQ. 0, "none: contour as before")
END BLOCK

! Test 5: toml file
BLOCK
  CALL WriteToml()
  CALL obj%Reset()
  CALL obj%ImportFromToml(tomlName="plot", filename=tomlName)
  CALL obj%SetCommandLine("")
  CALL OK(obj%opts%splotOpts%paletteName%chars() .EQ. "lapaz", &
          "toml: missing paletteName keeps the preset")
  CALL OK(obj%opts%splotOpts%numLevels .EQ. 5, "toml: numLevels")

  CALL obj%Reset()
  CALL obj%ImportFromToml(tomlName="user", filename=tomlName)
  CALL obj%SetCommandLine("")
  CALL obj%contour(x=x, y=x, z=z)
  CALL OK(CountText("# Define the batlow") .EQ. 1, "toml: palette")
  CALL OK(CountText("set cbrange [-") .EQ. 1, "toml: limits")
END BLOCK

CONTAINS

!> Selects a preset. The script file is written, but gnuplot does not run
SUBROUTINE Start(name)
  CHARACTER(*), INTENT(IN) :: name

  CALL obj%Reset()
  CALL obj%SetFilename(fname)
  CALL obj%SetCommandLine("")
  CALL obj%SetPreset(name)
END SUBROUTINE Start

!> Writes the toml file of test 5
SUBROUTINE WriteToml()
  INTEGER(I4B) :: unitno

  OPEN (NEWUNIT=unitno, FILE=tomlName, STATUS="REPLACE", ACTION="WRITE")
  WRITE (unitno, "(A)") "[plot]", 'preset = "paper_cmap_1"', &
    "[plot.splotOpts]", "numLevels = 5"
  WRITE (unitno, "(A)") "[user]", 'preset = "paper_cmap_1"', &
    'filename = "'//fname//'"', "runAfterWrite = false", &
    "[user.splotOpts]", 'paletteName = "batlow"', &
    "[user.cb.tick]", "lims = [-1.0, 1.0]"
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
  CHARACTER(256) :: msg
  INTEGER(I4B) :: unitno, ios
  LOGICAL(LGT) :: isok

  ans = 0
  OPEN (NEWUNIT=unitno, FILE=plt, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios, IOMSG=msg)
  IF (ios .NE. 0) RETURN
  readLoop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    isok = INDEX(line, text) .GT. 0
    IF (isWhole) isok = TRIM(ADJUSTL(line)) .EQ. text
    IF (isok) ans = ans + 1
  END DO readLoop
  CLOSE (unitno)
END FUNCTION CountHelper

END PROGRAM main
