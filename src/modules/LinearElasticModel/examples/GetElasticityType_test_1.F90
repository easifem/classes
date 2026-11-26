!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elasticity type of a small strain model
!
! Small strain models are isotropic.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%isotropic, &
          "GetElasticityType: isotropic")
END BLOCK
END PROGRAM main
