!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate sets the plot engine to PLPLOT

PROGRAM main
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_PLPLOT
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PLPlot_) :: plt

CALL e%SetQuietMode(math%yes)

! Test 1: a new object has the VTK engine, the default of AbstractPlot_
BLOCK
  CALL OK(plt%plotEngine .NE. PLOT_ENGINE_PLPLOT, &
          "default engine is not PLPLOT")
END BLOCK

! Test 2: Initiate sets the engine to PLPLOT
BLOCK
  CALL plt%Initiate()
  CALL OK(plt%plotEngine .EQ. PLOT_ENGINE_PLPLOT, &
          "Initiate sets PLPLOT engine")
END BLOCK

! Test 3: a second Initiate keeps the PLPLOT engine
BLOCK
  CALL plt%Initiate()
  CALL OK(plt%plotEngine .EQ. PLOT_ENGINE_PLPLOT, &
          "Initiate twice keeps PLPLOT engine")
END BLOCK

CALL plt%DEALLOCATE()
END PROGRAM main
