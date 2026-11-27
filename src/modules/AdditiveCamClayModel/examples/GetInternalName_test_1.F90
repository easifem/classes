!> author: Shion Shimizu
! date: 2026-11-27
! summary: Name of an internal variable
!
! The ten names; an empty string out of range.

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

  CALL OK(obj%GetInternalName(1) .EQ. "equivalentPlasticStrain" .AND. &
          obj%GetInternalName(2) .EQ. "preconsolidationPressure" .AND. &
          obj%GetInternalName(3) .EQ. "plasticVolumetricStrain" .AND. &
          obj%GetInternalName(4) .EQ. "voidRatio", &
          "GetInternalName: 1 to 4")
  CALL OK(obj%GetInternalName(5) .EQ. "elasticStrain11" .AND. &
          obj%GetInternalName(10) .EQ. "elasticStrain13", &
          "GetInternalName: elastic strain")
  CALL OK(LEN(obj%GetInternalName(11)) .EQ. 0, &
          "GetInternalName: out of range")
END BLOCK
END PROGRAM main
