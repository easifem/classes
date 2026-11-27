!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the material must give a plastic input
!
! The default is false; the test model requires its yield stress.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: OwnElasticTestModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: default and override
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(OwnElasticTestModel_) :: own

  CALL OK(obj%IsPlasticInputRequired(1), "IsPlasticInputRequired: override")
  CALL OK(.NOT. own%IsPlasticInputRequired(1), &
          "IsPlasticInputRequired: default")
END BLOCK
END PROGRAM main
