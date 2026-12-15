!> author: Shion Shimizu
! date: 2026-11-23
! summary: Elasticity type of a linear elastic model
!
! A linear elastic model is isotropic by default.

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
