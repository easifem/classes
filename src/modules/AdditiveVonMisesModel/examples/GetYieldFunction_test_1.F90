!> author: Shion Shimizu
! date: 2026-11-26
! summary: Value of the yield function
!
! Uniaxial stress `s` gives
! `f = sqrt(2/3) (|s| - sigma_y - H_iso alpha)`; the back stress moves
! the center.

PROGRAM main
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP, sy = 250.0_DFP, &
                        hiso = 1000.0_DFP
REAL(DFP), PARAMETER :: sqrt23 = 0.816496580927726032732428024901964_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: uniaxial stress, alpha and back stress
BLOCK
  TYPE(AdditiveVonMisesModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP), ALLOCATABLE :: props(:)
  REAL(DFP) :: stress(6), internal(7), f

  CALL linear%SetElasticParam(youngsModulus=200.0E3_DFP, &
                              poissonRatio=0.3_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(yieldStress=sy, isoHardening=hiso)
  props = obj%GetDefaultProps()
  internal = math%zero

  stress = math%zero
  stress(1) = sy
  f = obj%GetYieldFunction(props=props, stress=stress, internal=internal)
  CALL OK(ABS(f) .LT. tol * sy, "GetYieldFunction: on the surface")

  stress = math%zero
  f = obj%GetYieldFunction(props=props, stress=stress, internal=internal)
  CALL OK(ABS(f + sqrt23 * sy) .LT. tol * sy, &
          "GetYieldFunction: zero stress")

  internal(1) = 1.0E-2_DFP
  stress(1) = sy
  f = obj%GetYieldFunction(props=props, stress=stress, internal=internal)
  CALL OK(ABS(f + sqrt23 * hiso * internal(1)) .LT. tol * sy, &
          "GetYieldFunction: isotropic hardening")

  internal = math%zero
  internal(2:4) = [math%two, -math%one, -math%one] * sy / math%three
  f = obj%GetYieldFunction(props=props, stress=stress, internal=internal)
  CALL OK(ABS(f + sqrt23 * sy) .LT. tol * sy, &
          "GetYieldFunction: back stress at the stress")
END BLOCK
END PROGRAM main
