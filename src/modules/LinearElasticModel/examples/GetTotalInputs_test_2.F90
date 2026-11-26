!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of inputs of the other elasticity types
!
! Orthotropic and transversely isotropic: 3. Anisotropic: 1.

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
  CALL OK(obj%GetTotalInputs() .EQ. 3, "GetTotalInputs: orthotropic")
  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL OK(obj%GetTotalInputs() .EQ. 3, &
          "GetTotalInputs: transversely isotropic")
  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%GetTotalInputs() .EQ. 1, "GetTotalInputs: anisotropic")
END BLOCK
END PROGRAM main
