!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing ToNumber with the names of GetCoordinateSystemName

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: GetCoordinateSystemName
USE CoordOpt_Class, ONLY: TypeCoordOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names with the spelling of GetCoordinateSystemName
BLOCK
  CALL OK(TypeCoordOpt%ToNumber("PLANE_STRAIN") .EQ. &
          TypeCoordOpt%planeStrain, "ToNumber: PLANE_STRAIN")
  CALL OK(TypeCoordOpt%ToNumber("CYLINDRICAL") .EQ. &
          TypeCoordOpt%cylinderical, "ToNumber: CYLINDRICAL")
  CALL OK(TypeCoordOpt%ToNumber("axisym  ") .EQ. &
          TypeCoordOpt%twoD_Axisym, "ToNumber: lower case, blanks")
END BLOCK

! Test 2: the name of each id maps back to the same id
BLOCK
  INTEGER(I4B) :: ids(10), ii
  TYPE(String) :: astr

  ids = [TypeCoordOpt%oneD_H, TypeCoordOpt%oneD_V, TypeCoordOpt%twoD, &
         TypeCoordOpt%twoD_Axisym, TypeCoordOpt%planeStress, &
         TypeCoordOpt%planeStrain, TypeCoordOpt%threeD, &
         TypeCoordOpt%cartesian, TypeCoordOpt%cylinderical, &
         TypeCoordOpt%spherical]

  DO ii = 1, SIZE(ids)
    astr = GetCoordinateSystemName(ids(ii))
    CALL OK(TypeCoordOpt%ToNumber(astr%chars()) .EQ. ids(ii), &
            "ToNumber: round trip of "//astr%chars())
  END DO
  astr = ""
END BLOCK

END PROGRAM main
