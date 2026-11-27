!> author: Shion Shimizu
! date: 2026-11-27
! summary: Name of a plastic parameter
!
! The names with none and with a cone from the angles; an index out of
! range gives an empty string.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: none
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj

  CALL OK(obj%GetPlasticPropName(1) .EQ. "cohesion" .AND. &
          obj%GetPlasticPropName(2) .EQ. "cohesionHardeningModulus", &
          "GetPlasticPropName: cohesion")
  CALL OK(obj%GetPlasticPropName(3) .EQ. "eta" .AND. &
          obj%GetPlasticPropName(4) .EQ. "etaBar" .AND. &
          obj%GetPlasticPropName(5) .EQ. "xi", "GetPlasticPropName: none")
  CALL OK(LEN(obj%GetPlasticPropName(6)) .EQ. 0, &
          "GetPlasticPropName: out of range")
END BLOCK

! Test 2: the cone from the angles
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         matchType="outerCone")
  CALL OK(obj%GetPlasticPropName(3) .EQ. "frictionAngle" .AND. &
          obj%GetPlasticPropName(4) .EQ. "dilatancyAngle", &
          "GetPlasticPropName: angles")
  CALL OK(LEN(obj%GetPlasticPropName(5)) .EQ. 0, &
          "GetPlasticPropName: no xi with angles")
END BLOCK
END PROGRAM main
