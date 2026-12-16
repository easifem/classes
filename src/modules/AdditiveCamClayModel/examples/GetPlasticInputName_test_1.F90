!> author: Shion Shimizu
! date: 2026-11-27
! summary: Name of an input
!
! The names of the parameters, then `frictionAngle`; an empty string out of
! range.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL OK(obj%GetPlasticInputName(1) .EQ. "compressionIndex" .AND. &
          obj%GetPlasticInputName(11) .EQ. "minimumPressure", &
          "GetPlasticInputName: parameters")
  CALL OK(obj%GetPlasticInputName(12) .EQ. "frictionAngle", &
          "GetPlasticInputName: frictionAngle")
  CALL OK(LEN(obj%GetPlasticInputName(13)) .EQ. 0, &
          "GetPlasticInputName: out of range")
END BLOCK
END PROGRAM main
