!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of inputs of the model itself
!
! The default is the number of own parameters.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: one, and two with hardening
BLOCK
  TYPE(PlasticTestModel_) :: obj

  CALL OK(obj%GetTotalOwnInputs() .EQ. 1, "GetTotalOwnInputs: one")
  obj%hasHardening = .TRUE.
  CALL OK(obj%GetTotalOwnInputs() .EQ. 2, "GetTotalOwnInputs: two")
END BLOCK
END PROGRAM main
