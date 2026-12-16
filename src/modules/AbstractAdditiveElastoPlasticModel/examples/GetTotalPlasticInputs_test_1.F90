!> author: Shion Shimizu
! date: 2026-11-25
! summary: Number of plastic inputs
!
! The default is the number of plastic parameters.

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

  CALL OK(obj%GetTotalPlasticInputs() .EQ. 1, "GetTotalPlasticInputs: one")
  obj%hasHardening = .TRUE.
  CALL OK(obj%GetTotalPlasticInputs() .EQ. 2, "GetTotalPlasticInputs: two")
END BLOCK
END PROGRAM main
