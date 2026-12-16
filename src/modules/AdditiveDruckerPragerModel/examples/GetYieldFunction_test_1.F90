!> author: Shion Shimizu
! date: 2026-11-27
! summary: Value of the yield function
!
! The outer cone of `phi = 30` degree passes through the Mohr-Coulomb
! surface in triaxial compression: with `sigma_1 = sigma_2 = -q0` and
! `sigma_3 = (sigma_1 (1 + sin phi) - 2 c cos phi) / (1 - sin phi)`,
! `Phi = 0`. With the parameters given directly, a hydrostatic stress
! `p` gives `Phi = eta p - xi (c + H epsBar)`.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: coh = 10.0_DFP, q0 = 50.0_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: outer cone and Mohr-Coulomb in triaxial compression
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: sphi, cphi, sig(6), phiVal

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetAngleParam(cohesion=coh, frictionAngle=30.0_DFP, &
                         matchType="outerCone")

  sphi = SIN(30.0_DFP * math%pi / 180.0_DFP)
  cphi = COS(30.0_DFP * math%pi / 180.0_DFP)
  sig = math%zero
  sig(1:2) = -q0
  sig(3) = (-q0 * (math%one + sphi) - math%two * coh * cphi) / &
           (math%one - sphi)
  phiVal = obj%GetYieldFunction(props=obj%GetDefaultProps(), stress=sig, &
                                internal=[math%zero])
  CALL OK(ABS(phiVal) .LT. 1.0E-10_DFP * q0, &
          "GetYieldFunction: outer cone equals Mohr-Coulomb")
END BLOCK

! Test 2: hydrostatic stress with hardening
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: sig(6), phiVal, exact

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.25_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=coh, eta=0.5_DFP, etaBar=0.5_DFP, &
                    xi=1.2_DFP, hardening=100.0_DFP)

  sig = math%zero
  sig(1:3) = -q0
  phiVal = obj%GetYieldFunction(props=obj%GetDefaultProps(), stress=sig, &
                                internal=[0.01_DFP])
  exact = -0.5_DFP * q0 - 1.2_DFP * (coh + 100.0_DFP * 0.01_DFP)
  CALL OK(ABS(phiVal - exact) .LT. 1.0E-12_DFP * q0, &
          "GetYieldFunction: hydrostatic stress")
END BLOCK
END PROGRAM main
