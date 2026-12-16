!> author: Shion Shimizu
! date: 2026-11-27
! summary: Name of a plastic parameter
!
! The four names; an index out of range gives an empty string.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: plastic names
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj

  CALL OK(obj%GetPlasticPropName(1) .EQ. "cohesion" .AND. &
          obj%GetPlasticPropName(2) .EQ. "cohesionHardeningModulus", &
          "GetPlasticPropName: cohesion")
  CALL OK(obj%GetPlasticPropName(3) .EQ. "frictionAngle" .AND. &
          obj%GetPlasticPropName(4) .EQ. "dilatancyAngle", &
          "GetPlasticPropName: angles")
  CALL OK(LEN(obj%GetPlasticPropName(5)) .EQ. 0, &
          "GetPlasticPropName: out of range")
END BLOCK
END PROGRAM main
