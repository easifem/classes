!> author: Shion Shimizu
! date: 2026-11-27
! summary: Set the cone from the friction and dilatancy angles
!
! The plastic parameters are cohesion, hardening, friction angle and
! dilatancy angle. The dilatancy angle defaults to the friction angle.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: associative flow by default
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         matchType="outerCone")
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 6, "SetAngleParam: size of props")
  CALL OK(ALL(props(3:6) .EQ. [5.0_DFP, math%zero, 30.0_DFP, 30.0_DFP]), &
          "SetAngleParam: associative")
END BLOCK

! Test 2: dilatancy angle and hardening, any case of the match name
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         dilatancyAngle=10.0_DFP, matchType="PLANESTRAIN", &
                         hardening=100.0_DFP)
  props = obj%GetDefaultProps()

  CALL OK(ALL(props(3:6) .EQ. [5.0_DFP, 100.0_DFP, 30.0_DFP, 10.0_DFP]), &
          "SetAngleParam: non-associative")
  CALL OK(obj%GetPlasticPropName(3) .EQ. "frictionAngle", &
          "SetAngleParam: names of the angles")
END BLOCK
END PROGRAM main
