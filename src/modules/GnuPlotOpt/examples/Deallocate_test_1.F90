!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate the gnuplot options
!
! The tests check that:
!
! - Deallocate returns a set object to its default state,
! - the object can be used again,
! - a second call does nothing.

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

! Test 1: Deallocate returns to the default state
BLOCK
  CALL obj%Initiate()
  CALL obj%SetOptions(String("set grid"))
  CALL obj%SetScripts(String("plot x"))
  CALL obj%SetOutput("my_plot.png")
  CALL obj%SetTerm(termType="pngcairo")
  CALL obj%SetUseDefaultPreset(.FALSE.)
  CALL obj%SetTitle("title", color="red")
  CALL obj%SetXLabel("time")
  CALL obj%SetXLim([0.0_DFP, 1.0_DFP])
  CALL obj%SetYScale("log", logBase=2)
  obj%splotOpts%levels = [1.0_DFP, 2.0_DFP]
  obj%splotOpts%discreteLevel = .TRUE.
  obj%plotOpts%dataStyle = "lines"

  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated, "Deallocate: isInitiated")
  CALL OK(.NOT. ALLOCATED(obj%options), "Deallocate: options")
  CALL OK(.NOT. ALLOCATED(obj%scripts), "Deallocate: scripts")
  CALL OK(obj%output%LEN() .EQ. 0, "Deallocate: output")
  CALL OK(obj%useDefaultTerm, "Deallocate: useDefaultTerm")
  CALL OK(obj%useDefaultPreset, "Deallocate: useDefaultPreset")
  CALL OK(.NOT. obj%title%isConfigured, "Deallocate: title")
  CALL OK(.NOT. ALLOCATED(obj%title%text), "Deallocate: title text")
  CALL OK(.NOT. obj%xaxis%label%isConfigured, "Deallocate: x label")
  CALL OK(.NOT. obj%xaxis%tick%isConfigured, "Deallocate: x limits")
  CALL OK(obj%yaxis%tick%plotscale .EQ. 0, "Deallocate: y scale")
  CALL OK(obj%yaxis%tick%logBase .EQ. 10, "Deallocate: y logBase")
  CALL OK(.NOT. ALLOCATED(obj%splotOpts%levels), "Deallocate: levels")
  CALL OK(.NOT. obj%splotOpts%discreteLevel, "Deallocate: discreteLevel")
  CALL OK(obj%plotOpts%dataStyle%LEN() .EQ. 0, "Deallocate: dataStyle")
END BLOCK

! Test 2: a second call, then the object is used again
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%SetOptions(String("set key left"))
  CALL OK(obj%options(1)%chars() .EQ. "set key left", &
          "Deallocate: object reused")
END BLOCK

END PROGRAM main
