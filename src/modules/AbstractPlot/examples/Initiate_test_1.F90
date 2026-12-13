!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: AbstractPlot Initiate is a stub that raises an error

PROGRAM main
USE AbstractPlot_Class, ONLY: AbstractPlot_
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_NAME
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_VTK
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

! A child that keeps the Initiate of AbstractPlot_
TYPE, EXTENDS(AbstractPlot_) :: MyPlot_
END TYPE MyPlot_

TYPE(MyPlot_) :: obj

CALL e%SetQuietMode(math%yes)
! The stub raises an error; keep the program running to check it.
CALL e%SetStopOnError(math%no)

! Test 1: the default plot engine is VTK
BLOCK
  CALL OK(obj%plotEngine .EQ. PLOT_ENGINE_VTK, "default engine is VTK")
  CALL OK(TRIM(PLOT_ENGINE_NAME(obj%plotEngine)) .EQ. "VTK", &
          "engine name is VTK")
END BLOCK

! Test 2: Initiate of the base type reports NOT IMPLEMENTED
BLOCK
  CALL obj%Initiate()
  CALL OK(INDEX(e%GetLastMessage(), "NOT IMPLEMENTED") .GT. 0, &
          "Initiate is not implemented")
END BLOCK

CALL e%SetStopOnError(math%yes)
END PROGRAM main
