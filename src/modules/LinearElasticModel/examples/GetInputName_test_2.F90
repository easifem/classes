!> author: Shion Shimizu
! date: 2026-11-26
! summary: Names of the inputs of the other elasticity types
!
! Orthotropic and transversely isotropic: `youngsModulus`,
! `poissonRatio` and `shearModulus`. Anisotropic: `stiffness`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: orthotropic and transversely isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL OK(obj%GetInputName(1) .EQ. "youngsModulus" .AND. &
          obj%GetInputName(2) .EQ. "poissonRatio" .AND. &
          obj%GetInputName(3) .EQ. "shearModulus", &
          "GetInputName: orthotropic")
  CALL OK(LEN(obj%GetInputName(4)) .EQ. 0, "GetInputName: out of range")

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL OK(obj%GetInputName(3) .EQ. "shearModulus", &
          "GetInputName: transversely isotropic")
END BLOCK

! Test 2: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%GetInputName(1) .EQ. "stiffness" .AND. &
          LEN(obj%GetInputName(2)) .EQ. 0, "GetInputName: anisotropic")
END BLOCK
END PROGRAM main
