!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: AbstractPlot Deallocate resets the plot engine to VTK
!
! AbstractPlot_ is abstract. MyPlot_Class.F90 defines MyPlot_,
! a child that implements the deferred Initiate (it sets the Gmsh
! engine) and Display, and keeps the Deallocate of AbstractPlot_.
! That Deallocate sets plotEngine back to PLOT_ENGINE_VTK and raises
! no error, also through a CLASS(AbstractPlot_) pointer.

PROGRAM main
USE AbstractPlot_Class, ONLY: AbstractPlot_
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_GMSH
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_VTK
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE MyPlot_Class, ONLY: MyPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MyPlot_), TARGET :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)

! Test 1: Deallocate resets the engine to VTK, without an error
BLOCK
  CALL obj%Initiate()
  CALL OK(obj%plotEngine .EQ. PLOT_ENGINE_GMSH, "Initiate sets Gmsh")
  CALL obj%DEALLOCATE()
  CALL OK(obj%plotEngine .EQ. PLOT_ENGINE_VTK, "Deallocate sets VTK")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "Deallocate: no error")
END BLOCK

! Test 2: the same through a CLASS(AbstractPlot_) pointer
BLOCK
  CLASS(AbstractPlot_), POINTER :: plot
  plot => obj
  CALL plot%Initiate()
  CALL plot%DEALLOCATE()
  CALL OK(plot%plotEngine .EQ. PLOT_ENGINE_VTK, &
          "pointer: Deallocate sets VTK")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "pointer: no error")
  NULLIFY (plot)
END BLOCK

CALL e%SetStopOnError(math%yes)
END PROGRAM main
