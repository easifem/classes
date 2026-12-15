!> author: Shion Shimizu
! date: 2026-11-23
! summary: Plastic models
!
! The default is false: the model has no plastic strain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the default is false
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(.NOT. obj%IsPlastic(), "IsPlastic: false")
END BLOCK
END PROGRAM main
