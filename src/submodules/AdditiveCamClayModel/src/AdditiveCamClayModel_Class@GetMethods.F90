! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: Shion Shimizu
! date: 2026-11-27
! summary: Get methods of AdditiveCamClayModel_

SUBMODULE(AdditiveCamClayModel_Class) GetMethods
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModelValidateModel
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModelDisplay
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: Display
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE VoigtUtility, ONLY: VoigtDev
USE VoigtUtility, ONLY: VoigtStressNorm
USE VoigtUtility, ONLY: VoigtTrace
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AdditiveCamClayModel_Class@GetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                               ValidateModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateModel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ValidateModel()"
#endif

CHARACTER(:), ALLOCATABLE :: reason

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractAdditiveElastoPlasticModelValidateModel(obj=obj, isok=isok, &
                                                     msg=reason)

IF (isok .AND. obj%yieldType .EQ. CC_YIELD_UNKNOWN) THEN
  isok = .FALSE.
  reason = "the model name is not known; it should be modifiedCamClay "// &
           "or originalCamClay"
ELSE IF (isok .AND. obj%elasticityType .EQ. CC_ELASTIC_UNKNOWN) THEN
  isok = .FALSE.
  reason = "elasticity is not known; it should be constantPoisson, "// &
           "constantShear or hyperelastic"
END IF

IF (PRESENT(msg)) msg = reason

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ValidateModel

!----------------------------------------------------------------------------
!                                                       GetTotalPlasticInputs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalPlasticInputs
ans = CAMCLAY_TOTAL_INPUTS
END PROCEDURE obj_GetTotalPlasticInputs

!----------------------------------------------------------------------------
!                                                         GetPlasticInputName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPlasticInputName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPlasticInputName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (indx .EQ. CC_INPUT_PHI) THEN
  ans = "frictionAngle"
ELSE
  ans = obj%GetPlasticPropName(indx)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetPlasticInputName

!----------------------------------------------------------------------------
!                                                      IsPlasticInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsPlasticInputRequired
SELECT CASE (indx)
CASE (CC_LAMBDA, CC_KAPPA, CC_E0, CC_PREF)
  ans = .TRUE.
CASE (CC_NU)
  ans = obj%elasticityType .EQ. CC_ELASTIC_POISSON
CASE (CC_G0)
  ans = obj%elasticityType .NE. CC_ELASTIC_POISSON
CASE DEFAULT
  ans = .FALSE.
END SELECT
END PROCEDURE obj_IsPlasticInputRequired

!----------------------------------------------------------------------------
!                                                       PlasticPropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PlasticPropsFromInput
INTEGER(I4B) :: ii
REAL(DFP) :: phi

props(1:CAMCLAY_TOTAL_PROPS) = math%zero
props(CC_NU) = 0.3_DFP
props(CC_OCR) = math%one

DO ii = 1, CAMCLAY_TOTAL_PROPS
  IF (isGiven(ii)) props(ii) = vals(ii)
END DO

IF (isGiven(CC_INPUT_PHI)) THEN
  ! triaxial compression: M = 6 sin(phi) / (3 - sin(phi))
  phi = vals(CC_INPUT_PHI) * math%pi / 180.0_DFP
  props(CC_M) = math%six * SIN(phi) / (math%three - SIN(phi))
END IF

! values that the options do not use keep their defaults
IF (obj%pc0Given) props(CC_OCR) = math%one
IF (.NOT. obj%pc0Given) props(CC_PC0) = math%zero

isok = isGiven(CC_M) .NEQV. isGiven(CC_INPUT_PHI)

IF (.NOT. PRESENT(msg)) RETURN
msg = ""
IF (.NOT. isok) msg = "give criticalStateRatio or frictionAngle, and not both"
END PROCEDURE obj_PlasticPropsFromInput

!----------------------------------------------------------------------------
!                                                        ValidatePlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidatePlasticProps
CHARACTER(:), ALLOCATABLE :: reason

reason = ""
IF (props(CC_KAPPA) .LE. math%zero .OR. &
    props(CC_LAMBDA) .LE. props(CC_KAPPA)) THEN
  reason = "0 < swellingIndex < compressionIndex is needed"
ELSE IF (props(CC_M) .LE. math%zero .OR. props(CC_E0) .LE. math%zero &
         .OR. props(CC_PREF) .LE. math%zero) THEN
  reason = "criticalStateRatio, voidRatio and referencePressure should "// &
           "be positive"
ELSE IF (props(CC_OCR) .LT. math%one) THEN
  reason = "OCR should be >= 1"
ELSE
  reason = ElasticPropsError(obj%elasticityType, props)
END IF

isok = LEN(reason) .EQ. 0
IF (PRESENT(msg)) msg = reason
END PROCEDURE obj_ValidatePlasticProps

!----------------------------------------------------------------------------
!                                                           ElasticPropsError
!----------------------------------------------------------------------------

!> Reason why the parameters of the elastic law are not admissible, or an
! empty string: the Poisson ratio of `constantPoisson`, a positive shear
! modulus at `referencePressure` for the other laws

PURE FUNCTION ElasticPropsError(elasticityType, props) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: elasticityType
  REAL(DFP), INTENT(IN) :: props(:)
  CHARACTER(:), ALLOCATABLE :: ans

  ans = ""

  SELECT CASE (elasticityType)
  CASE (CC_ELASTIC_POISSON)
    IF (props(CC_NU) .LE. math%minus_one .OR. &
        props(CC_NU) .GE. math%half) THEN
      ans = "poissonRatio should be in (-1, 0.5)"
    END IF
  CASE (CC_ELASTIC_SHEAR)
    IF (props(CC_G0) .LE. math%zero) ans = "shearModulus should be positive"
  CASE DEFAULT
    IF (props(CC_G0) + props(CC_ALPHA) * props(CC_PREF) .LE. math%zero) THEN
      ans = "the shear modulus at referencePressure should be positive"
    END IF
  END SELECT
END FUNCTION ElasticPropsError

!----------------------------------------------------------------------------
!                                                        GetTotalPlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalPlasticProps
ans = CAMCLAY_TOTAL_PROPS
END PROCEDURE obj_GetTotalPlasticProps

!----------------------------------------------------------------------------
!                                                          GetPlasticPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPlasticPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPlasticPropName()"
#endif

CHARACTER(24), PARAMETER :: names(CAMCLAY_TOTAL_PROPS) = [ &
                            "compressionIndex        ", &
                            "swellingIndex           ", &
                            "criticalStateRatio      ", &
                            "voidRatio               ", &
                            "poissonRatio            ", &
                            "shearModulus            ", &
                            "couplingCoefficient     ", &
                            "referencePressure       ", &
                            "OCR                     ", &
                            "preconsolidationPressure", &
                            "minimumPressure         "]

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = ""
IF (indx .GE. 1 .AND. indx .LE. CAMCLAY_TOTAL_PROPS) ans = TRIM(names(indx))

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetPlasticPropName

!----------------------------------------------------------------------------
!                                                            GetTotalInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInternal
ans = CAMCLAY_TOTAL_INTERNAL
END PROCEDURE obj_GetTotalInternal

!----------------------------------------------------------------------------
!                                                             GetInternalName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInternalName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInternalName()"
#endif

CHARACTER(2), PARAMETER :: comp(6) = ["11", "22", "33", "12", "23", "13"]

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (indx)
CASE (1)
  ans = "equivalentPlasticStrain"
CASE (CC_INDX_PC)
  ans = "preconsolidationPressure"
CASE (CC_INDX_EPSVP)
  ans = "plasticVolumetricStrain"
CASE (CC_INDX_VOID)
  ans = "voidRatio"
CASE (CC_INDX_ELASTIC:CC_INDX_ELASTIC + 5)
  ans = "elasticStrain"//comp(indx - CC_INDX_ELASTIC + 1)
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInternalName

!----------------------------------------------------------------------------
!                                                        IsStressLikeInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsStressLikeInternal
ans = indx .EQ. CC_INDX_PC
END PROCEDURE obj_IsStressLikeInternal

!----------------------------------------------------------------------------
!                                                          IsTangentSymmetric
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsTangentSymmetric
! The consistent tangent is unsymmetric: the flow direction depends on
! p_c (MCC: df/dp = 2p - p_c), and the hypoelastic laws have pressure
! dependent (secant) moduli. Only the elastic tangent of the
! hyperelastic law is symmetric.
ans = .FALSE.
END PROCEDURE obj_IsTangentSymmetric

!----------------------------------------------------------------------------
!                                                        IsElasticityConstant
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElasticityConstant
ans = .FALSE.
END PROCEDURE obj_IsElasticityConstant

!----------------------------------------------------------------------------
!                                                            UsesElasticModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_UsesElasticModel
ans = .FALSE.
END PROCEDURE obj_UsesElasticModel

!----------------------------------------------------------------------------
!                                                             GetElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElasticParam()"
#endif

TYPE(LinearElasticModel_) :: linear

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ReferenceLinear(obj, linear)
CALL linear%GetElasticParam( &
  poissonRatio=poissonRatio, shearModulus=shearModulus, lambda=lambda, &
  youngsModulus=youngsModulus, stiffnessPower=stiffnessPower, C=C, &
  invC=invC, nrowC=nrowC, ncolC=ncolC, nrowInvC=nrowInvC, ncolInvC=ncolInvC)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElasticParam

!----------------------------------------------------------------------------
!                                                                        GetC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetC()"
#endif

TYPE(LinearElasticModel_) :: linear

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ReferenceLinear(obj, linear)
CALL linear%GetC(C=C, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetC

!----------------------------------------------------------------------------
!                                                                     GetInvC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInvC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInvC()"
#endif

TYPE(LinearElasticModel_) :: linear

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ReferenceLinear(obj, linear)
CALL linear%GetInvC(invC=invC, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInvC

!----------------------------------------------------------------------------
!                                                           GetElasticityType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticityType
TYPE(LinearElasticModel_) :: linear

ans = linear%GetElasticityType()
END PROCEDURE obj_GetElasticityType

!----------------------------------------------------------------------------
!                                                            GetYieldFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetYieldFunction
REAL(DFP) :: p, q, pc, MM

MM = props(CC_M)
p = -VoigtTrace(stress) / math%three
q = math%sqrt_three_by_two * VoigtStressNorm(VoigtDev(stress))
pc = internal(CC_INDX_PC)

ans = math%one
IF (pc .LE. math%zero) RETURN

IF (obj%yieldType .EQ. CC_YIELD_MODIFIED) THEN
  ans = (q**2 / MM**2 + p * (p - pc)) / pc**2
ELSE IF (p .GT. math%zero) THEN
  ans = (q + MM * p * LOG(p / pc)) / pc
END IF
END PROCEDURE obj_GetYieldFunction

!----------------------------------------------------------------------------
!                                                                     Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractInfinitesimalStrainModelDisplay(obj=obj, msg=msg, unitNo=unitNo)
CALL Display(obj%yieldType, "yieldType (1 MCC, 2 OCC): ", unitNo=unitNo)
CALL Display(obj%elasticityType, "elasticityType: ", unitNo=unitNo)
CALL Display(obj%pc0Given, "pc0Given: ", unitNo=unitNo)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                             ReferenceLinear
!----------------------------------------------------------------------------

!> Linear elastic model of the reference moduli of the default parameters,
! with the plane flags of obj

SUBROUTINE ReferenceLinear(obj, linear)
  CLASS(AdditiveCamClayModel_), INTENT(IN) :: obj
  TYPE(LinearElasticModel_), INTENT(INOUT) :: linear

  REAL(DFP), ALLOCATABLE :: props(:)
  REAL(DFP) :: KK, GG

  props = obj%GetDefaultProps()
  KK = math%zero
  GG = math%zero
  IF (SIZE(props) .EQ. obj%GetTotalProps()) THEN
    CALL obj%GetReferenceElasticParam(props=props, bulkModulus=KK, &
                                      shearModulus=GG)
  END IF

  CALL linear%SetBulkShearModulus(bulkModulus=KK, shearModulus=GG)
  CALL linear%SetPlaneStrain(obj%isPlaneStrain())
  CALL linear%SetPlaneStress(obj%isPlaneStress())
END SUBROUTINE ReferenceLinear

END SUBMODULE GetMethods
