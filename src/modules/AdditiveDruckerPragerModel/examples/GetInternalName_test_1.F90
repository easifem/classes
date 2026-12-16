!> author: Shion Shimizu
! date: 2026-11-27
! summary: Name of an internal variable
!
! `equivalentPlasticStrain`, and an empty string out of range.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name and out of range
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj

  CALL OK(obj%GetInternalName(1) .EQ. "equivalentPlasticStrain", &
          "GetInternalName: 1")
  CALL OK(LEN(obj%GetInternalName(2)) .EQ. 0, &
          "GetInternalName: out of range")
END BLOCK
END PROGRAM main
