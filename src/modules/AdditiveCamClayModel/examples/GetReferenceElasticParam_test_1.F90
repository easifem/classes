!> author: Shion Shimizu
! date: 2026-11-27
! summary: Bulk and shear modulus at referencePressure
!
! kappa = 0.04, e0 = 1 (kappa* = 0.02), `pRef` = 100: K = 5000.
! `constantPoisson` (nu = 0.3): G = 1.5 (1 - 2 nu) / (1 + nu) K;
! `constantShear`: G; hyperelastic: mu0 + alpha `pRef`.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0D-12
CHARACTER(15), PARAMETER :: laws(3) = ["constantPoisson", &
                                       "constantShear  ", &
                                       "hyperelastic   "]
REAL(DFP) :: Gex(3)

CALL e%SetQuietMode(math%yes)

Gex = [1.5_DFP * 0.4_DFP / 1.3_DFP * 5000.0_DFP, 3000.0_DFP, &
       3000.0_DFP + 20.0_DFP * 100.0_DFP]

! Test 1: the three laws
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: KK, GG
  INTEGER(I4B) :: ii

  DO ii = 1, 3
    CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                      swellingIndex=0.04_DFP, M=1.2_DFP, &
                      voidRatio=math%one, referencePressure=100.0_DFP, &
                      elasticity=TRIM(laws(ii)), poissonRatio=0.3_DFP, &
                      shearModulus=3000.0_DFP, couplingCoefficient=20.0_DFP)
    CALL obj%GetReferenceElasticParam(props=obj%GetDefaultProps(), &
                                      bulkModulus=KK, shearModulus=GG)
    CALL OK(ABS(KK - 5000.0_DFP) .LT. tol * 5000.0_DFP .AND. &
            ABS(GG - Gex(ii)) .LT. tol * Gex(ii), &
            "GetReferenceElasticParam: "//TRIM(laws(ii)))
  END DO
END BLOCK
END PROGRAM main
