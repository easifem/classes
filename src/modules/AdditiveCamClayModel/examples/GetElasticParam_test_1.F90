!> author: Shion Shimizu
! date: 2026-11-27
! summary: Elastic parameters of the reference moduli
!
! Take `constantPoisson` with nu = 0.3 at `pRef` = 100, kappa* = 0.02.
! Then K = 5000. The Poisson ratio of the reference moduli is 0.3.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0D-12

CALL e%SetQuietMode(math%yes)

! Test 1: Poisson ratio and shear modulus
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: nu, GG, Gex

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, poissonRatio=0.3_DFP)
  CALL obj%GetElasticParam(poissonRatio=nu, shearModulus=GG)
  Gex = 1.5_DFP * 0.4_DFP / 1.3_DFP * 5000.0_DFP
  CALL OK(ABS(nu - 0.3_DFP) .LT. tol .AND. ABS(GG - Gex) .LT. tol * Gex, &
          "GetElasticParam: nu and G of the reference moduli")
END BLOCK
END PROGRAM main
