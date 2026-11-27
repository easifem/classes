!> author: Shion Shimizu
! date: 2026-11-27
! summary: Set the default plastic parameters after the elastic block
!
! E = 150 and nu = 0.25 give K = 100 and G = 60. The plastic parameters are
! cohesion, hardening, friction angle and dilatancy angle. The dilatancy
! angle defaults to the friction angle, the hardening to zero.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: defaults
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP)
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 6, "SetParam: size of props")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol * 100.0_DFP .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol * 60.0_DFP, &
          "SetParam: elastic block kept")
  CALL OK(ALL(props(3:6) .EQ. [5.0_DFP, math%zero, 30.0_DFP, 30.0_DFP]), &
          "SetParam: associative, no hardening")
END BLOCK

! Test 2: dilatancy angle and hardening
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                    dilatancyAngle=10.0_DFP, hardening=500.0_DFP)
  props = obj%GetDefaultProps()

  CALL OK(ALL(props(3:6) .EQ. [5.0_DFP, 500.0_DFP, 30.0_DFP, 10.0_DFP]), &
          "SetParam: non-associative, hardening")
END BLOCK
END PROGRAM main
