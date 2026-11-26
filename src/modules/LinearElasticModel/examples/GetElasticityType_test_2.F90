!> author: Shion Shimizu
! date: 2026-11-26
! summary: Elasticity type set by SetElasticityType

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the three other types
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%orthotropic, &
          "GetElasticityType: orthotropic")
  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%transIsotropic, &
          "GetElasticityType: transversely isotropic")
  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%GetElasticityType() .EQ. TypeElasticityOpt%anisotropic, &
          "GetElasticityType: anisotropic")
END BLOCK
END PROGRAM main
