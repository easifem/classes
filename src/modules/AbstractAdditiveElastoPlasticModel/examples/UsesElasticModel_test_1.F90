!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the model uses an elastic model
!
! The default is true; a model with its own elasticity returns false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: OwnElasticTestModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: default and own elasticity
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(OwnElasticTestModel_) :: own

  CALL OK(obj%UsesElasticModel(), "UsesElasticModel: default true")
  CALL OK(.NOT. own%UsesElasticModel(), "UsesElasticModel: own elasticity")
END BLOCK
END PROGRAM main
