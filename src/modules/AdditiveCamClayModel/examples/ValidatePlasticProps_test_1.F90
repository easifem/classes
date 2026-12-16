!> author: Shion Shimizu
! date: 2026-11-27
! summary: Check the parameters of a point
!
! The checks are 0 < kappa < lambda, positive M, e0 and `pRef`, and
! OCR >= 1. The Poisson ratio of `constantPoisson` and the shear modulus
! of the other laws must also be valid.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: base(11) = [0.2_DFP, 0.04_DFP, 1.2_DFP, 1.0_DFP, &
                                    0.3_DFP, 0.0_DFP, 0.0_DFP, 100.0_DFP, &
                                    1.0_DFP, 0.0_DFP, 0.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: constantPoisson
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: props(11)
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidatePlasticProps(props=base, isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidatePlasticProps: admissible")
  props = base
  props(2) = 0.2_DFP
  CALL obj%ValidatePlasticProps(props=props, isok=isok, msg=msg)
  CALL OK(.NOT. isok, "ValidatePlasticProps: kappa = lambda")
  props = base
  props(9) = 0.5_DFP
  CALL obj%ValidatePlasticProps(props=props, isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "OCR") .GT. 0, &
          "ValidatePlasticProps: OCR < 1")
  props = base
  props(5) = math%half
  CALL obj%ValidatePlasticProps(props=props, isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "poissonRatio") .GT. 0, &
          "ValidatePlasticProps: poissonRatio = 0.5")
END BLOCK

! Test 2: constantShear needs a positive shear modulus
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: props(11)
  LOGICAL(LGT) :: isok

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, elasticity="constantShear", &
                    shearModulus=3000.0_DFP)
  props = obj%GetDefaultProps()
  CALL obj%ValidatePlasticProps(props=props, isok=isok)
  CALL OK(isok, "ValidatePlasticProps: constantShear")
  props(6) = math%zero
  CALL obj%ValidatePlasticProps(props=props, isok=isok)
  CALL OK(.NOT. isok, "ValidatePlasticProps: zero shear modulus")
END BLOCK
END PROGRAM main
