!> author: Shion Shimizu
! date: 2026-11-27
! summary: Internal variables of an initial stress
!
! Isotropic p0 = 100: `p_c` = p0 (normally consolidated), OCR = 4 gives
! 4 p0, the void ratio is e0. The model rejects a tensile stress. It
! also rejects a `p_c0` below the yield surface through the stress.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0D-12

CALL e%SetQuietMode(math%yes)

! Test 1: OCR = 1 and 4
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: stress(6), internal(10)
  INTEGER(I4B) :: info

  stress = math%zero
  stress(1:3) = -100.0_DFP
  CALL MakeModel(obj, math%one)
  CALL obj%InitializeInternal(props=obj%GetDefaultProps(), stress=stress, &
                              internal=internal, info=info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%elastic .AND. &
          ABS(internal(2) - 100.0_DFP) .LT. tol * 100.0_DFP .AND. &
          internal(4) .EQ. math%one, "InitializeInternal: NC state")
  CALL MakeModel(obj, 4.0_DFP)
  CALL obj%InitializeInternal(props=obj%GetDefaultProps(), stress=stress, &
                              internal=internal, info=info)
  CALL OK(ABS(internal(2) - 400.0_DFP) .LT. tol * 400.0_DFP, &
          "InitializeInternal: OCR = 4")
  stress(1:3) = 10.0_DFP
  CALL obj%InitializeInternal(props=obj%GetDefaultProps(), stress=stress, &
                              internal=internal, info=info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%failure, &
          "InitializeInternal: tension is rejected")
END BLOCK

! Test 2: given p_c0 below the yield surface through the stress
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: stress(6), internal(10)
  INTEGER(I4B) :: info

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, &
                    preconsolidationPressure=80.0_DFP)
  stress = math%zero
  stress(1:3) = -100.0_DFP
  CALL obj%InitializeInternal(props=obj%GetDefaultProps(), stress=stress, &
                              internal=internal, info=info)
  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%failure, &
          "InitializeInternal: p_c0 below the stress")
END BLOCK

CONTAINS

!> Modified Cam clay with the overconsolidation ratio OCR

SUBROUTINE MakeModel(obj, OCR)
  TYPE(AdditiveCamClayModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: OCR

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, OCR=OCR)
END SUBROUTINE MakeModel
END PROGRAM main
