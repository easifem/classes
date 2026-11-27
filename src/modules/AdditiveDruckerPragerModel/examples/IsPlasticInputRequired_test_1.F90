!> author: Shion Shimizu
! date: 2026-11-27
! summary: True for the plastic inputs that the material must give
!
! The material must give the cohesion, and eta and xi (none) or the
! friction angle (a cone from the angles).

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: none, the default of the type
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj

  CALL OK(obj%IsPlasticInputRequired(1) .AND. &
          obj%IsPlasticInputRequired(3) .AND. &
          obj%IsPlasticInputRequired(5), &
          "IsPlasticInputRequired: c, eta, xi")
  CALL OK(.NOT. obj%IsPlasticInputRequired(2) .AND. &
          .NOT. obj%IsPlasticInputRequired(4), &
          "IsPlasticInputRequired: hardening, etaBar")
END BLOCK

! Test 2: the cone from the angles
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         matchType="innerCone")
  CALL OK(obj%IsPlasticInputRequired(1) .AND. obj%IsPlasticInputRequired(3), &
          "IsPlasticInputRequired: c, frictionAngle")
  CALL OK(.NOT. obj%IsPlasticInputRequired(2) .AND. &
          .NOT. obj%IsPlasticInputRequired(4), &
          "IsPlasticInputRequired: hardening, dilatancyAngle")
END BLOCK
END PROGRAM main
