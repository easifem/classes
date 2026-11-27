!> author: Shion Shimizu
! date: 2026-11-27
! summary: True for associative flow
!
! The tangent is symmetric if `eta = etaBar`, that is if the dilatancy
! angle equals the friction angle.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: angles and direct parameters
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)

  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         matchType="outerCone")
  CALL OK(obj%IsTangentSymmetric(obj%GetDefaultProps()), &
          "IsTangentSymmetric: associative angles")
  CALL obj%SetAngleParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                         dilatancyAngle=10.0_DFP, matchType="outerCone")
  CALL OK(.NOT. obj%IsTangentSymmetric(obj%GetDefaultProps()), &
          "IsTangentSymmetric: non-associative angles")
  CALL obj%SetParam(cohesion=5.0_DFP, eta=0.5_DFP, etaBar=0.5_DFP, &
                    xi=1.2_DFP)
  CALL OK(obj%IsTangentSymmetric(obj%GetDefaultProps()), &
          "IsTangentSymmetric: eta = etaBar")
END BLOCK
END PROGRAM main
