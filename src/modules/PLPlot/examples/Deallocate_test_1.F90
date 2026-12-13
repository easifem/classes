!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate leaves the plot engine set to PLPLOT

PROGRAM main
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_PLPLOT
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PLPlot_) :: plt

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate after Initiate keeps the PLPLOT engine
BLOCK
  CALL plt%Initiate()
  CALL plt%DEALLOCATE()
  CALL OK(plt%plotEngine .EQ. PLOT_ENGINE_PLPLOT, &
          "Deallocate keeps PLPLOT engine")
END BLOCK

! Test 2: Deallocate on a new object sets the PLPLOT engine
BLOCK
  TYPE(PLPlot_) :: plt2
  CALL plt2%DEALLOCATE()
  CALL OK(plt2%plotEngine .EQ. PLOT_ENGINE_PLPLOT, &
          "Deallocate of new object sets PLPLOT engine")
END BLOCK

END PROGRAM main
