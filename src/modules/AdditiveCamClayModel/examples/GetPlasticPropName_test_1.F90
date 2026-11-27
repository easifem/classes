!> author: Shion Shimizu
! date: 2026-11-27
! summary: Name of a parameter
!
! The eleven names; an empty string out of range.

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

  CALL OK(obj%GetPlasticPropName(1) .EQ. "compressionIndex" .AND. &
          obj%GetPlasticPropName(2) .EQ. "swellingIndex" .AND. &
          obj%GetPlasticPropName(3) .EQ. "criticalStateRatio", &
          "GetPlasticPropName: 1 to 3")
  CALL OK(obj%GetPlasticPropName(8) .EQ. "referencePressure" .AND. &
          obj%GetPlasticPropName(10) .EQ. "preconsolidationPressure" .AND. &
          obj%GetPlasticPropName(11) .EQ. "minimumPressure", &
          "GetPlasticPropName: 8 to 11")
  CALL OK(LEN(obj%GetPlasticPropName(12)) .EQ. 0, &
          "GetPlasticPropName: out of range")
END BLOCK
END PROGRAM main
