!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the model supports an elastic model
!
! The default accepts isotropic elasticity with constant moduli. It
! refuses the other elasticity types of `LinearElasticModel_`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic is supported
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL OK(obj%IsElasticModelSupported(linear), &
          "IsElasticModelSupported: isotropic")
END BLOCK

! Test 2: the other elasticity types are not supported
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: types(3) = [TypeElasticityOpt%orthotropic, &
                                         TypeElasticityOpt%transIsotropic, &
                                         TypeElasticityOpt%anisotropic]
  CHARACTER(*), PARAMETER :: names(3) = [CHARACTER(22) :: &
                                         "orthotropic", &
                                         "transversely isotropic", &
                                         "anisotropic"]

  DO ii = 1, SIZE(types)
    CALL linear%SetElasticityType(elasticityType=types(ii), symmetryAxis=3)
    CALL OK(.NOT. obj%IsElasticModelSupported(linear), &
            "IsElasticModelSupported: "//TRIM(names(ii)))
  END DO
END BLOCK
END PROGRAM main
