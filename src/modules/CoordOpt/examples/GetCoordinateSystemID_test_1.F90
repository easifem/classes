!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetCoordinateSystemID function of CoordOpt_Class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: GetCoordinateSystemID
USE CoordOpt_Class, ONLY: GetCoordinateSystemName
USE CoordOpt_Class, ONLY: TypeCoordOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: each known name gives its coordinate option
BLOCK
  CALL OK(GetCoordinateSystemID("1D_H") .EQ. TypeCoordOpt%oneD_H, &
          "GetCoordinateSystemID: 1D_H")
  CALL OK(GetCoordinateSystemID("1D_V") .EQ. TypeCoordOpt%oneD_V, &
          "GetCoordinateSystemID: 1D_V")
  CALL OK(GetCoordinateSystemID("2D") .EQ. TypeCoordOpt%twoD, &
          "GetCoordinateSystemID: 2D")
  CALL OK(GetCoordinateSystemID("AXISYM") .EQ. &
          TypeCoordOpt%twoD_Axisym, "GetCoordinateSystemID: AXISYM")
  CALL OK(GetCoordinateSystemID("PLANE_STRESS") .EQ. &
          TypeCoordOpt%planeStress, "GetCoordinateSystemID: PLANE_STRESS")
  CALL OK(GetCoordinateSystemID("PLANE_STRAIN") .EQ. &
          TypeCoordOpt%planeStrain, "GetCoordinateSystemID: PLANE_STRAIN")
  CALL OK(GetCoordinateSystemID("3D") .EQ. TypeCoordOpt%threeD, &
          "GetCoordinateSystemID: 3D")
  CALL OK(GetCoordinateSystemID("CARTESIAN") .EQ. &
          TypeCoordOpt%cartesian, "GetCoordinateSystemID: CARTESIAN")
  CALL OK(GetCoordinateSystemID("CYLINDRICAL") .EQ. &
          TypeCoordOpt%cylinderical, "GetCoordinateSystemID: CYLINDRICAL")
  CALL OK(GetCoordinateSystemID("SPHERICAL") .EQ. &
          TypeCoordOpt%spherical, "GetCoordinateSystemID: SPHERICAL")
END BLOCK

! Test 2: trailing blanks are ignored, unknown names give the default
BLOCK
  CALL OK(GetCoordinateSystemID("3D   ") .EQ. TypeCoordOpt%threeD, &
          "GetCoordinateSystemID: trailing blanks")
  CALL OK(GetCoordinateSystemID("UNKNOWN") .EQ. TypeCoordOpt%default, &
          "GetCoordinateSystemID: unknown name gives default")
END BLOCK

! Test 3: name of an id maps back to the same id
BLOCK
  INTEGER(I4B) :: ids(10), ii
  TYPE(String) :: astr
  LOGICAL :: isok

  ids = [TypeCoordOpt%oneD_H, TypeCoordOpt%oneD_V, TypeCoordOpt%twoD, &
         TypeCoordOpt%twoD_Axisym, TypeCoordOpt%planeStress, &
         TypeCoordOpt%planeStrain, TypeCoordOpt%threeD, &
         TypeCoordOpt%cartesian, TypeCoordOpt%cylinderical, &
         TypeCoordOpt%spherical]

  isok = .TRUE.
  DO ii = 1, SIZE(ids)
    astr = GetCoordinateSystemName(ids(ii))
    isok = isok .AND. (GetCoordinateSystemID(astr%chars()) .EQ. ids(ii))
  END DO

  CALL OK(isok, "GetCoordinateSystemID: round trip with Name")
  astr = ""
END BLOCK

END PROGRAM main
