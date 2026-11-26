!> author: Shion Shimizu
! date: 2026-11-26
! summary: Names of the parameters of the other elasticity types

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL OK(obj%GetPropName(1) .EQ. "youngsModulusX" .AND. &
          obj%GetPropName(5) .EQ. "poissonRatioXZ" .AND. &
          obj%GetPropName(9) .EQ. "shearModulusYZ", &
          "GetPropName: orthotropic")
  CALL OK(LEN(obj%GetPropName(10)) .EQ. 0, "GetPropName: out of range")
END BLOCK

! Test 2: transversely isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL OK(obj%GetPropName(2) .EQ. "youngsModulusNormal" .AND. &
          obj%GetPropName(4) .EQ. "poissonRatioPlaneNormal" .AND. &
          obj%GetPropName(5) .EQ. "shearModulusPlaneNormal", &
          "GetPropName: transversely isotropic")
END BLOCK

! Test 3: anisotropic, the upper triangle row by row
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%GetPropName(1) .EQ. "stiffness11" .AND. &
          obj%GetPropName(2) .EQ. "stiffness12" .AND. &
          obj%GetPropName(7) .EQ. "stiffness22" .AND. &
          obj%GetPropName(21) .EQ. "stiffness66", &
          "GetPropName: anisotropic")
  CALL OK(LEN(obj%GetPropName(22)) .EQ. 0, &
          "GetPropName: anisotropic, out of range")
END BLOCK
END PROGRAM main
