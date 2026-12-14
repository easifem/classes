!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a VTKPlot_ object
!
! VTKPlot_ holds no data. Deallocate only resets the plot engine to
! PLOT_ENGINE_VTK.

PROGRAM main
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_GNUPLOT
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_VTK
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

TYPE(VTKPlot_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! Test 1: Deallocate resets the plot engine
BLOCK
  obj%plotEngine = PLOT_ENGINE_GNUPLOT
  CALL obj%DEALLOCATE()
  CALL OK(obj%plotEngine .EQ. PLOT_ENGINE_VTK, &
          "Deallocate: plotEngine is PLOT_ENGINE_VTK")
END BLOCK

END PROGRAM main
