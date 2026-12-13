!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetFilename, SetOutput, SetCommandLine, SetTerm,
! SetUseDefaultPreset and Reset of GnuPlot_
!
! These methods only store settings in obj%opts. Nothing is written
! until a plot method (or Initiate) is called.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: SetFilename stores the name of the script (without .plt)
BLOCK
  CALL obj%SetFilename("myplot")
  CALL OK(obj%opts%filename%chars() .EQ. "myplot", "SetFilename")
END BLOCK

! Test 2: SetOutput stores the name of the output file
BLOCK
  CALL obj%SetOutput("myplot.png")
  CALL OK(obj%opts%output%chars() .EQ. "myplot.png", "SetOutput")
END BLOCK

! Test 3: SetCommandLine with a command switches the run on
BLOCK
  CALL obj%SetCommandLine("gnuplot -p")
  CALL OK(obj%opts%commandline%chars() .EQ. "gnuplot -p", &
          "SetCommandLine: command")
  CALL OK(obj%opts%runAfterWrite, "SetCommandLine: runAfterWrite true")
END BLOCK

! Test 4: SetCommandLine with an empty string switches the run off
BLOCK
  CALL obj%SetCommandLine("")
  CALL OK(obj%opts%commandline%LEN() .EQ. 0, &
          "SetCommandLine: empty command")
  CALL OK(.NOT. obj%opts%runAfterWrite, &
          "SetCommandLine: runAfterWrite false")
END BLOCK

! Test 5: SetUseDefaultPreset
BLOCK
  CALL obj%SetUseDefaultPreset(.FALSE.)
  CALL OK(.NOT. obj%opts%useDefaultPreset, "SetUseDefaultPreset false")
  CALL obj%SetUseDefaultPreset(.TRUE.)
  CALL OK(obj%opts%useDefaultPreset, "SetUseDefaultPreset true")
END BLOCK

! Test 6: SetTerm; missing arguments take the default values
BLOCK
  CALL obj%SetTerm(termType="pngcairo", termFontSize=14)
  CALL OK(.NOT. obj%opts%useDefaultTerm, "SetTerm: useDefaultTerm false")
  CALL OK(obj%opts%termType%chars() .EQ. "pngcairo", "SetTerm: termType")
  CALL OK(obj%opts%termFontSize .EQ. 14, "SetTerm: termFontSize")
  CALL OK(ALL(obj%opts%termSize .EQ. [640, 480]), &
          "SetTerm: default termSize")
END BLOCK

! Test 7: Reset restores the default file name, terminal and command
BLOCK
  CALL obj%Reset()
  CALL OK(obj%opts%useDefaultTerm, "Reset: useDefaultTerm")
  CALL OK(TRIM(obj%opts%filename%chars()) .EQ. "gnuplot_script", &
          "Reset: filename")
  CALL OK(TRIM(obj%opts%commandline%chars()) .EQ. "gnuplot --persist", &
          "Reset: commandline")
  CALL OK(obj%opts%runAfterWrite, "Reset: runAfterWrite")
END BLOCK

END PROGRAM main
