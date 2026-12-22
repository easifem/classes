!> author: Shion Shimizu
! date: 2026-12-22
! summary: A child of AbstractPlot_ for the AbstractPlot tests
!
! AbstractPlot_ is abstract. MyPlot_ implements the deferred Initiate
! (it sets the Gmsh engine) and Display (it writes msg and "my plot"),
! and keeps the Deallocate of AbstractPlot_.

MODULE MyPlot_Class
USE AbstractPlot_Class, ONLY: AbstractPlot_
USE AbstractPlot_Class, ONLY: PLOT_ENGINE_GMSH
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: I4B
USE ParameterList, ONLY: ParameterList_
IMPLICIT NONE
PRIVATE

PUBLIC :: MyPlot_

TYPE, EXTENDS(AbstractPlot_) :: MyPlot_
CONTAINS
  PROCEDURE, PASS(obj) :: Initiate => my_Initiate
  PROCEDURE, PASS(obj) :: Display => my_Display
END TYPE MyPlot_

CONTAINS

SUBROUTINE my_Initiate(obj, param)
  CLASS(MyPlot_), INTENT(INOUT) :: obj
  TYPE(ParameterList_), OPTIONAL, INTENT(IN) :: param
  obj%plotEngine = PLOT_ENGINE_GMSH
END SUBROUTINE my_Initiate

SUBROUTINE my_Display(obj, msg, unitno)
  CLASS(MyPlot_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: msg
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  CALL Display(msg//"my plot", unitno=unitno)
END SUBROUTINE my_Display

END MODULE MyPlot_Class
