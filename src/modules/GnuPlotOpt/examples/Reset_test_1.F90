!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the gnuplot options to the defaults
!
! The tests change some options, call Reset and check that:
!
! - the terminal, preset, command line and run flags are back to the
!   defaults,
! - the options and scripts are deallocated,
! - the file name is the default name `gnuplot_script`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GnuPlotOpt_Class, ONLY: GnuPlotOpt_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GnuPlotOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetTerm(termType="pngcairo")
CALL obj%SetUseDefaultPreset(.FALSE.)
CALL obj%SetFilename("my_plot")
CALL obj%SetCommandLine("")
CALL obj%SetOptions(String("set grid"))
CALL obj%SetScripts(String("plot x"), reset=.TRUE.)
obj%pauseAfterDraw = .TRUE.
obj%pauseSeconds = 1.0_DFP

CALL obj%Reset()

! Test 1: flags and command line are back to the defaults
BLOCK
  CALL OK(obj%useDefaultTerm, "Reset: useDefaultTerm")
  CALL OK(obj%useDefaultPreset, "Reset: useDefaultPreset")
  CALL OK(obj%runAfterWrite, "Reset: runAfterWrite")
  CALL OK(.NOT. obj%pauseAfterDraw, "Reset: pauseAfterDraw")
  CALL OK(obj%pauseSeconds .EQ. 0.0_DFP, "Reset: pauseSeconds")
  CALL OK(obj%commandline%chars() .EQ. "gnuplot --persist", &
          "Reset: commandline")
END BLOCK

! Test 2: options and scripts are removed
BLOCK
  CALL OK(.NOT. ALLOCATED(obj%options), "Reset: options removed")
  CALL OK(.NOT. ALLOCATED(obj%scripts), "Reset: scripts removed")
END BLOCK

! Test 3: default file name
BLOCK
  CALL OK(TRIM(obj%filename%chars()) .EQ. "gnuplot_script", &
          "Reset: filename")
END BLOCK

END PROGRAM main
