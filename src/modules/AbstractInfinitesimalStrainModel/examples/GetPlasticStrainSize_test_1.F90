!> author: Shion Shimizu
! date: 2026-11-23
! summary: Size of the plastic strain
!
! A model that is not plastic has no plastic strain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: zero for a model that is not plastic
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%GetPlasticStrainSize() .EQ. 0, "GetPlasticStrainSize: 0")
END BLOCK
END PROGRAM main
