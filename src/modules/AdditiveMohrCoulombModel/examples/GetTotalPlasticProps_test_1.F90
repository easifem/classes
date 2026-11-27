!> author: Shion Shimizu
! date: 2026-11-27
! summary: Number of plastic parameters
!
! Four: cohesion, hardening, friction angle and dilatancy angle.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: four
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj

  CALL OK(obj%GetTotalPlasticProps() .EQ. 4, "GetTotalPlasticProps: 4")
END BLOCK
END PROGRAM main
