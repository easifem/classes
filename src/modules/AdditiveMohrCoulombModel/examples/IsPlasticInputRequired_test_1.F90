!> author: Shion Shimizu
! date: 2026-11-27
! summary: True for the plastic inputs that the material must give
!
! The material must give the cohesion and the friction angle, but not the
! hardening modulus and the dilatancy angle.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the four plastic inputs
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj

  CALL OK(obj%IsPlasticInputRequired(1) .AND. obj%IsPlasticInputRequired(3), &
          "IsPlasticInputRequired: cohesion, frictionAngle")
  CALL OK(.NOT. obj%IsPlasticInputRequired(2) .AND. &
          .NOT. obj%IsPlasticInputRequired(4), &
          "IsPlasticInputRequired: hardening, dilatancyAngle")
END BLOCK
END PROGRAM main
