!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ImportFromToml of GnuPlot_
!
! ImportFromToml(tomlName, filename) reads the table [tomlName] of a
! TOML file and passes it to ImportFromToml(table). The keys are
! described in GnuPlotOpt_Class. Here the settings are read from
! GnuPlot_test.toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "GnuPlot_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="gnuplot", filename=tomlFileName)

! Test 1: general settings
BLOCK
  CALL OK(obj%opts%filename%chars() .EQ. "gp_toml", "filename")
  CALL OK(.NOT. obj%opts%runAfterWrite, "runAfterWrite")
  CALL OK(.NOT. obj%opts%useDefaultPreset, "useDefaultPreset")
  CALL OK(SIZE(obj%opts%options) .EQ. 2, "options: size")
  CALL OK(obj%opts%options(2)%chars() .EQ. "set key left", &
          "options: second")
END BLOCK

! Test 2: terminal
BLOCK
  CALL OK(.NOT. obj%opts%useDefaultTerm, "term: useDefaultTerm")
  CALL OK(obj%opts%termType%chars() .EQ. "pngcairo", "term: termType")
  CALL OK(ALL(obj%opts%termSize .EQ. [800, 600]), "term: termSize")
  CALL OK(obj%opts%termFont%chars() .EQ. "Arial", "term: termFont")
  CALL OK(obj%opts%termFontSize .EQ. 12, "term: termFontSize")
END BLOCK

! Test 3: x axis
BLOCK
  CALL OK(obj%opts%xaxis%label%isConfigured, "x label: isConfigured")
  CALL OK(obj%opts%xaxis%label%text .EQ. "time", "x label: text")
  CALL OK(obj%opts%xaxis%tick%isConfigured, "x tick: isConfigured")
  CALL OK(ALL(ABS(obj%opts%xaxis%tick%lims - [0.0_DFP, 10.0_DFP]) &
              .LT. tol), "x tick: lims")
  CALL OK(.NOT. obj%opts%yaxis%label%isConfigured, &
          "y label: not configured")
END BLOCK

! Test 4: plot and splot options
BLOCK
  CALL OK(obj%opts%plotOpts%dataStyle%chars() .EQ. "lines", &
          "plotOpts: dataStyle")
  CALL OK(obj%opts%splotOpts%numLevels .EQ. 5, "splotOpts: numLevels")
  CALL OK(obj%opts%splotOpts%paletteName%chars() .EQ. "jet", &
          "splotOpts: paletteName")
END BLOCK

! Test 5: the settings are used by a plot
BLOCK
  CALL obj%plot(x1=x, y1=x, ls1="w l")
  CALL OK(CountText("gp_toml.plt", "set term pngcairo size 800,600") &
          .EQ. 1, "script: terminal")
  CALL OK(CountText("gp_toml.plt", 'set xlabel "time"') .EQ. 1, &
          "script: x label")
  CALL OK(CountText("gp_toml.plt", "set xrange [") .EQ. 1, &
          "script: x range")
  CALL OK(CountText("gp_toml.plt", "set key left") .EQ. 1, &
          "script: option")
END BLOCK

CONTAINS

!> Number of lines of file filepath that contain text
FUNCTION CountText(filepath, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  CHARACTER(1024) :: line
  INTEGER(I4B) :: unitno, ios
  LOGICAL(LGT) :: isok

  ans = 0
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    isok = INDEX(line, text) .GT. 0
    IF (isok) ans = ans + 1
  END DO
  CLOSE (unitno)
END FUNCTION CountText

END PROGRAM main
