!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ToNumber method of CoordOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: TypeCoordOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: each known name gives its coordinate option
BLOCK
  CALL OK(TypeCoordOpt%ToNumber("ONED_H") .EQ. TypeCoordOpt%oneD_H, &
          "ToNumber: ONED_H")
  CALL OK(TypeCoordOpt%ToNumber("ONED_V") .EQ. TypeCoordOpt%oneD_V, &
          "ToNumber: ONED_V")
  CALL OK(TypeCoordOpt%ToNumber("TWOD") .EQ. TypeCoordOpt%twoD, &
          "ToNumber: TWOD")
  CALL OK(TypeCoordOpt%ToNumber("TWOD_AXISYM") .EQ. &
          TypeCoordOpt%twoD_Axisym, "ToNumber: TWOD_AXISYM")
  CALL OK(TypeCoordOpt%ToNumber("THREED") .EQ. TypeCoordOpt%threeD, &
          "ToNumber: THREED")
  CALL OK(TypeCoordOpt%ToNumber("PLANESTRESS") .EQ. &
          TypeCoordOpt%planeStress, "ToNumber: PLANESTRESS")
  CALL OK(TypeCoordOpt%ToNumber("PLANESTRAIN") .EQ. &
          TypeCoordOpt%planeStrain, "ToNumber: PLANESTRAIN")
  CALL OK(TypeCoordOpt%ToNumber("CARTESIAN") .EQ. &
          TypeCoordOpt%cartesian, "ToNumber: CARTESIAN")
  CALL OK(TypeCoordOpt%ToNumber("CYLINDERICAL") .EQ. &
          TypeCoordOpt%cylinderical, "ToNumber: CYLINDERICAL")
  CALL OK(TypeCoordOpt%ToNumber("SPHERICAL") .EQ. &
          TypeCoordOpt%spherical, "ToNumber: SPHERICAL")
END BLOCK

! Test 2: the name is not case sensitive
BLOCK
  CALL OK(TypeCoordOpt%ToNumber("threeD") .EQ. TypeCoordOpt%threeD, &
          "ToNumber: lower case threeD")
  CALL OK(TypeCoordOpt%ToNumber("planeStrain") .EQ. &
          TypeCoordOpt%planeStrain, "ToNumber: mixed case planeStrain")
END BLOCK

! Test 3: an unknown name gives the Cartesian option
BLOCK
  INTEGER(I4B) :: ans
  ans = TypeCoordOpt%ToNumber("UNKNOWN")
  CALL OK(ans .EQ. TypeCoordOpt%cartesian, &
          "ToNumber: unknown name gives CARTESIAN")
END BLOCK

END PROGRAM main
