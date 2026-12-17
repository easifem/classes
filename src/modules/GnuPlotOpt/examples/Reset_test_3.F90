!> author: Shion Shimizu
! date: 2026-12-17
! summary: Reset returns every option to its default
!
! The tests change options that the old routine kept, call Reset and
! check that:
!
! - the output, title, axes and terminal are back to the defaults,
! - the plot and splot options are back to the defaults,
! - `isInitiated` does not change.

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

CALL obj%Initiate()
CALL obj%SetOutput("my_plot.png")
CALL obj%SetTerm(termType="pngcairo", termSize=[800, 600])
CALL obj%SetTitle("my title")
CALL obj%SetXLabel("time")
CALL obj%SetXLim([0.0_DFP, 1.0_DFP])
CALL obj%SetYScale("log")
CALL obj%SetCBLim([0.0_DFP, 1.0_DFP])
obj%plotOpts%scaleData = .TRUE.
ALLOCATE (obj%plotOpts%lspecs(2))
obj%splotOpts%fill = .TRUE.
obj%splotOpts%numLevels = 5
ALLOCATE (obj%splotOpts%levels(3))
obj%splotOpts%levels = 1.0_DFP
obj%multiplotIndex = 3

CALL obj%Reset()

! Test 1: output, title and axes
BLOCK
  CALL OK(obj%output%LEN() .EQ. 0, "Reset: output")
  CALL OK(.NOT. obj%title%isConfigured, "Reset: title")
  CALL OK(.NOT. obj%xaxis%label%isConfigured, "Reset: x label")
  CALL OK(.NOT. obj%xaxis%tick%isConfigured, "Reset: x tick")
  CALL OK(.NOT. obj%xaxis%tick%hasLims, "Reset: x limits")
  CALL OK(.NOT. obj%yaxis%tick%isConfigured, "Reset: y scale")
  CALL OK(.NOT. obj%cbAxis%tick%hasLims, "Reset: cb limits")
END BLOCK

! Test 2: terminal
BLOCK
  CALL OK(obj%termType .EQ. "wxt", "Reset: termType")
  CALL OK(ALL(obj%termSize .EQ. [640, 480]), "Reset: termSize")
  CALL OK(obj%termFontSize .EQ. 10, "Reset: termFontSize")
END BLOCK

! Test 3: plot, splot and multiplot options
BLOCK
  CALL OK(.NOT. obj%plotOpts%scaleData, "Reset: scaleData")
  CALL OK(.NOT. ALLOCATED(obj%plotOpts%lspecs), "Reset: lspecs")
  CALL OK(.NOT. obj%splotOpts%fill, "Reset: fill")
  CALL OK(obj%splotOpts%numLevels .EQ. 10, "Reset: numLevels")
  CALL OK(.NOT. ALLOCATED(obj%splotOpts%levels), "Reset: levels")
  CALL OK(obj%multiplotIndex .EQ. 0, "Reset: multiplotIndex")
END BLOCK

! Test 4: isInitiated
BLOCK
  TYPE(GnuPlotOpt_) :: obj2

  CALL OK(obj%isInitiated, "Reset: isInitiated stays true")
  CALL obj2%Reset()
  CALL OK(.NOT. obj2%isInitiated, "Reset: isInitiated stays false")
END BLOCK

END PROGRAM main
