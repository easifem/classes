!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing GetCoordinateSystemID with any case and component names

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: GetCoordinateSystemID
USE CoordOpt_Class, ONLY: TypeCoordOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name is not case sensitive
BLOCK
  CALL OK(GetCoordinateSystemID("plane_strain") .EQ. &
          TypeCoordOpt%planeStrain, "GetCoordinateSystemID: plane_strain")
  CALL OK(GetCoordinateSystemID("3d") .EQ. TypeCoordOpt%threeD, &
          "GetCoordinateSystemID: 3d")
  CALL OK(GetCoordinateSystemID("Cylindrical") .EQ. &
          TypeCoordOpt%cylinderical, "GetCoordinateSystemID: Cylindrical")
END BLOCK

! Test 2: the component names of CoordOpt_ are valid
BLOCK
  CALL OK(GetCoordinateSystemID("ONED_V") .EQ. TypeCoordOpt%oneD_V, &
          "GetCoordinateSystemID: ONED_V")
  CALL OK(GetCoordinateSystemID("twoD_Axisym") .EQ. &
          TypeCoordOpt%twoD_Axisym, "GetCoordinateSystemID: twoD_Axisym")
  CALL OK(GetCoordinateSystemID("planeStress") .EQ. &
          TypeCoordOpt%planeStress, "GetCoordinateSystemID: planeStress")
END BLOCK

END PROGRAM main
