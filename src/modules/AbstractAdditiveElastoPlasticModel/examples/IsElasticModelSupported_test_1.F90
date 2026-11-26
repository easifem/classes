!> author: Shion Shimizu
! date: 2026-11-25
! summary: True if the model supports an elastic model
!
! The default accepts isotropic elasticity with constant moduli only.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: AnisotropicTestElastic_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic and anisotropic
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  TYPE(AnisotropicTestElastic_) :: aniso

  CALL OK(obj%IsElasticModelSupported(linear), &
          "IsElasticModelSupported: isotropic")
  CALL OK(.NOT. obj%IsElasticModelSupported(aniso), &
          "IsElasticModelSupported: anisotropic")
END BLOCK
END PROGRAM main
