!> author: Shion Shimizu
! date: 2026-11-27
! summary: Number of plastic parameters
!
! Five with `none`: cohesion, hardening, `eta`, `etaBar` and `xi`. Four
! with a cone from the angles.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: none and outerCone
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL OK(obj%GetTotalPlasticProps() .EQ. 5, "GetTotalPlasticProps: none")

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         matchType="outerCone")
  CALL OK(obj%GetTotalPlasticProps() .EQ. 4, &
          "GetTotalPlasticProps: outerCone")
END BLOCK
END PROGRAM main
