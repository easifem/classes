!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetCoordinateSystemName function of CoordOpt_Class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: GetCoordinateSystemName
USE CoordOpt_Class, ONLY: TypeCoordOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(String) :: astr

CALL e%SetQuietMode(math%yes)

! Test 1: one and two dimensional options
BLOCK
  astr = GetCoordinateSystemName(TypeCoordOpt%oneD_H)
  CALL OK(astr%chars() .EQ. "1D_H", "GetCoordinateSystemName: oneD_H")

  astr = GetCoordinateSystemName(TypeCoordOpt%oneD_V)
  CALL OK(astr%chars() .EQ. "1D_V", "GetCoordinateSystemName: oneD_V")

  astr = GetCoordinateSystemName(TypeCoordOpt%twoD)
  CALL OK(astr%chars() .EQ. "2D", "GetCoordinateSystemName: twoD")

  astr = GetCoordinateSystemName(TypeCoordOpt%twoD_Axisym)
  CALL OK(astr%chars() .EQ. "AXISYM", &
          "GetCoordinateSystemName: twoD_Axisym")

  astr = GetCoordinateSystemName(TypeCoordOpt%planeStress)
  CALL OK(astr%chars() .EQ. "PLANE_STRESS", &
          "GetCoordinateSystemName: planeStress")

  astr = GetCoordinateSystemName(TypeCoordOpt%planeStrain)
  CALL OK(astr%chars() .EQ. "PLANE_STRAIN", &
          "GetCoordinateSystemName: planeStrain")
END BLOCK

! Test 2: three dimensional and curvilinear options
BLOCK
  astr = GetCoordinateSystemName(TypeCoordOpt%threeD)
  CALL OK(astr%chars() .EQ. "3D", "GetCoordinateSystemName: threeD")

  astr = GetCoordinateSystemName(TypeCoordOpt%cylinderical)
  CALL OK(astr%chars() .EQ. "CYLINDRICAL", &
          "GetCoordinateSystemName: cylinderical")

  astr = GetCoordinateSystemName(TypeCoordOpt%spherical)
  CALL OK(astr%chars() .EQ. "SPHERICAL", &
          "GetCoordinateSystemName: spherical")
END BLOCK

! Test 3: Cartesian option, and the default name for an unknown id
BLOCK
  astr = GetCoordinateSystemName(TypeCoordOpt%cartesian)
  CALL OK(astr%chars() .EQ. "CARTESIAN", &
          "GetCoordinateSystemName: cartesian")

  astr = GetCoordinateSystemName(-1)
  CALL OK(astr%chars() .EQ. TypeCoordOpt%default_char, &
          "GetCoordinateSystemName: unknown id gives default")
END BLOCK

astr = ""

END PROGRAM main
