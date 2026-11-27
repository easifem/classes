!> author: Shion Shimizu
! date: 2026-11-27
! summary: True for the inputs that the material must give
!
! `compressionIndex`, `swellingIndex`, `voidRatio` and
! `referencePressure` always;
! `poissonRatio` with `constantPoisson`, `shearModulus` with the other laws.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: constantPoisson (the default of the type)
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  LOGICAL(LGT) :: req(12)
  INTEGER(I4B) :: ii

  req = [(obj%IsPlasticInputRequired(ii), ii=1, 12)]
  CALL OK(ALL(req([1, 2, 4, 8])), &
          "IsPlasticInputRequired: lambda, kappa, e0, pRef")
  CALL OK(req(5) .AND. .NOT. req(6), "IsPlasticInputRequired: poissonRatio")
  CALL OK(.NOT. ANY(req([3, 9, 12])), &
          "IsPlasticInputRequired: M, OCR, frictionAngle optional")
END BLOCK

! Test 2: constantShear
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, elasticity="constantShear", &
                    shearModulus=3000.0_DFP)
  CALL OK(obj%IsPlasticInputRequired(6) .AND. &
          .NOT. obj%IsPlasticInputRequired(5), &
          "IsPlasticInputRequired: shearModulus")
END BLOCK
END PROGRAM main
