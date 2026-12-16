!> author: Shion Shimizu
! date: 2026-11-27
! summary: True for associative flow
!
! The tangent is symmetric if the dilatancy angle equals the friction
! angle.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: associative and non-associative
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  TYPE(LinearElasticModel_) :: linear

  CALL linear%SetElasticParam(youngsModulus=150.0_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP)
  CALL OK(obj%IsTangentSymmetric(obj%GetDefaultProps()), &
          "IsTangentSymmetric: associative")
  CALL obj%SetParam(cohesion=5.0_DFP, frictionAngle=30.0_DFP, &
                    dilatancyAngle=10.0_DFP)
  CALL OK(.NOT. obj%IsTangentSymmetric(obj%GetDefaultProps()), &
          "IsTangentSymmetric: non-associative")
END BLOCK
END PROGRAM main
