!> author: Shion Shimizu
! date: 2026-11-27
! summary: Set the cone parameters directly
!
! E = 150 and nu = 0.25 give K = 100 and G = 60. The plastic parameters
! (cohesion, hardening, `eta`, `etaBar`, `xi`) follow the elastic block.
! A missing hardening modulus is zero.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: with hardening
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=5.0_DFP, eta=0.5_DFP, etaBar=0.3_DFP, &
                    xi=1.2_DFP, hardening=10.0_DFP)
  props = obj%GetDefaultProps()

  CALL OK(SIZE(props) .EQ. 7, "SetParam: size of props")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol * 100.0_DFP .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol * 60.0_DFP, &
          "SetParam: elastic block kept")
  CALL OK(ALL(props(3:7) .EQ. [5.0_DFP, 10.0_DFP, 0.5_DFP, 0.3_DFP, &
          1.2_DFP]), "SetParam: plastic parameters")
END BLOCK

! Test 2: without hardening
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=5.0_DFP, eta=0.5_DFP, etaBar=0.5_DFP, &
                    xi=1.2_DFP)
  props = obj%GetDefaultProps()

  CALL OK(props(4) .EQ. math%zero, "SetParam: no hardening")
END BLOCK
END PROGRAM main
