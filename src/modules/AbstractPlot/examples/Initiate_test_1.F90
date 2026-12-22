!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: AbstractPlot Initiate is deferred; a child implements it
!
! AbstractPlot_ is abstract and Initiate is a deferred binding: a child
! type must implement it, or the child does not compile. MyPlot_Class.F90
! defines MyPlot_, whose Initiate sets the Gmsh engine.
! A call through a CLASS(AbstractPlot_) pointer runs it.

PROGRAM main
USE AbstractPlot_Class, ONLY: AbstractPlot_
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_GMSH
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_NAME
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_VTK
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MyPlot_Class, ONLY: MyPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MyPlot_), TARGET :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the default plot engine is VTK
BLOCK
  CALL OK(obj%plotEngine .EQ. PLOT_ENGINE_VTK, "default engine is VTK")
  CALL OK(TRIM(PLOT_ENGINE_NAME(obj%plotEngine)) .EQ. "VTK", &
          "engine name is VTK")
END BLOCK

! Test 2: Initiate through a CLASS(AbstractPlot_) pointer runs the
! Initiate of the child
BLOCK
  CLASS(AbstractPlot_), POINTER :: plot
  plot => obj
  CALL plot%Initiate()
  CALL OK(plot%plotEngine .EQ. PLOT_ENGINE_GMSH, &
          "Initiate of the child sets Gmsh")
  NULLIFY (plot)
END BLOCK

END PROGRAM main
