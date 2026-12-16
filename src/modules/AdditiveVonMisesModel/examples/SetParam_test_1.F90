!> author: Shion Shimizu
! date: 2026-11-26
! summary: Set the default plastic parameters after the elastic block
!
! E = 150 and nu = 0.25 give K = 100 and G = 60. The plastic parameters
! follow the elastic block; missing hardening moduli are zero.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: yield stress and isotropic hardening
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(yieldStress=math%two, isoHardening=math%three)
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 5, "SetParam: size of props")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol * 100.0_DFP .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol * 60.0_DFP, &
          "SetParam: elastic block kept")
  CALL OK(props(3) .EQ. math%two .AND. props(4) .EQ. math%three .AND. &
          props(5) .EQ. math%zero, "SetParam: plastic parameters")
END BLOCK

! Test 2: kinematic hardening only
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(yieldStress=math%two, kinHardening=5.0_DFP)
  props = obj%GetDefaultProps()

  CALL OK(props(4) .EQ. math%zero .AND. props(5) .EQ. 5.0_DFP, &
          "SetParam: kinematic hardening")
END BLOCK
END PROGRAM main
