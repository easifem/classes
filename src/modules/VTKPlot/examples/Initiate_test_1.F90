!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a VTKPlot_ object
!
! Initiate sets the plot engine to PLOT_ENGINE_VTK. The optional
! parameter list is not used.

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

! Test 1: Initiate without a parameter list
BLOCK
  obj%plotEngine = PLOT_ENGINE_GNUPLOT
  CALL obj%Initiate()
  CALL OK(obj%plotEngine .EQ. PLOT_ENGINE_VTK, &
          "Initiate: plotEngine is PLOT_ENGINE_VTK")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
