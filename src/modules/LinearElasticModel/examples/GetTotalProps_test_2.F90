!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of parameters of the other elasticity types
!
! 9 (orthotropic), 5 (transversely isotropic), 21 (anisotropic), 0 for an
! unknown type.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the four types and an unknown one
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL OK(obj%GetTotalProps() .EQ. 9, "GetTotalProps: orthotropic")
  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL OK(obj%GetTotalProps() .EQ. 5, &
          "GetTotalProps: transversely isotropic")
  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%GetTotalProps() .EQ. 21, "GetTotalProps: anisotropic")
  CALL obj%SetElasticityType(99)
  CALL OK(obj%GetTotalProps() .EQ. 0, "GetTotalProps: unknown type")
END BLOCK
END PROGRAM main
