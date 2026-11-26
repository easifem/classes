!> author: Shion Shimizu
! date: 2026-11-26
! summary: True for every input of a type other than isotropic
!
! An isotropic material gives any two of the five constants.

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

  CALL OK(.NOT. obj%IsInputRequired(1) .AND. &
          .NOT. obj%IsInputRequired(2), "IsInputRequired: isotropic")
END BLOCK

! Test 2: orthotropic and anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL OK(obj%IsInputRequired(1) .AND. obj%IsInputRequired(3), &
          "IsInputRequired: orthotropic")
  CALL OK(.NOT. obj%IsInputRequired(4), "IsInputRequired: out of range")

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%IsInputRequired(1) .AND. .NOT. obj%IsInputRequired(2), &
          "IsInputRequired: anisotropic")
END BLOCK
END PROGRAM main
