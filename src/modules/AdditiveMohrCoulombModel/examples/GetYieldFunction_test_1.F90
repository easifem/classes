!> author: Shion Shimizu
! date: 2026-11-27
! summary: Value of the yield function
!
! `c = 10`, `phi = 30` degree. A point of the compression meridian,
! `sigma_1 = sigma_2` and
! `sigma_3 = (sigma_1 (1 + sin phi) - 2 c cos phi) / (1 - sin phi)`,
! gives `Phi = 0` in any order of the components. A hydrostatic stress
! `p` gives `Phi = 2 p sin(phi) - 2 (c + H epsBar) cos(phi)`.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: coh = 10.0_DFP, q0 = 50.0_DFP
REAL(DFP) :: sphi, cphi

CALL e%SetQuietMode(math%yes)

sphi = SIN(30.0_DFP * math%pi / 180.0_DFP)
cphi = COS(30.0_DFP * math%pi / 180.0_DFP)

! Test 1: compression meridian
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: sig(6), phiVal

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.3_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=coh, frictionAngle=30.0_DFP)

  sig = math%zero
  sig(2:3) = -q0
  sig(1) = (-q0 * (math%one + sphi) - math%two * coh * cphi) / &
           (math%one - sphi)
  phiVal = obj%GetYieldFunction(props=obj%GetDefaultProps(), stress=sig, &
                                internal=[math%zero])
  CALL OK(ABS(phiVal) .LT. 1.0E-10_DFP * q0, &
          "GetYieldFunction: on the compression meridian")
END BLOCK

! Test 2: hydrostatic stress with hardening
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: sig(6), phiVal, exact

  CALL linear%SetElasticParam(youngsModulus=1.0E4_DFP, &
                              poissonRatio=0.3_DFP)
  CALL obj%SetElasticModel(linear)
  CALL obj%SetParam(cohesion=coh, frictionAngle=30.0_DFP, &
                    hardening=500.0_DFP)

  sig = math%zero
  sig(1:3) = -q0
  phiVal = obj%GetYieldFunction(props=obj%GetDefaultProps(), stress=sig, &
                                internal=[0.01_DFP])
  exact = -math%two * q0 * sphi - &
          math%two * (coh + 500.0_DFP * 0.01_DFP) * cphi
  CALL OK(ABS(phiVal - exact) .LT. 1.0E-12_DFP * q0, &
          "GetYieldFunction: hydrostatic stress")
END BLOCK
END PROGRAM main
