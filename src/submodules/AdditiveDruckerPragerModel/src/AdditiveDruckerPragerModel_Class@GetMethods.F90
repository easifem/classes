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
! summary: Get methods of AdditiveDruckerPragerModel_

SUBMODULE(AdditiveDruckerPragerModel_Class) GetMethods
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModelPlasticPropsFromInput
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModelValidateModel
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE VoigtUtility, ONLY: VoigtDev
USE VoigtUtility, ONLY: VoigtStressNorm
USE VoigtUtility, ONLY: VoigtTrace
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AdditiveDruckerPragerModel_Class@GetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                      IsPlasticInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsPlasticInputRequired
ans = indx .EQ. DP_C

IF (obj%matchType .EQ. DP_MATCH_NONE) THEN
  ans = ans .OR. indx .EQ. DP_ETA .OR. indx .EQ. DP_XI
ELSE
  ans = ans .OR. indx .EQ. DP_PHI
END IF
END PROCEDURE obj_IsPlasticInputRequired

!----------------------------------------------------------------------------
!                                                       PlasticPropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PlasticPropsFromInput
CALL AbstractAdditiveElastoPlasticModelPlasticPropsFromInput( &
  obj=obj, vals=vals, isGiven=isGiven, props=props, isok=isok, msg=msg)

! associative flow if the dilatancy angle (etaBar with none, the same
! index) is not given
IF (.NOT. isGiven(DP_PSI)) props(DP_PSI) = props(DP_PHI)
END PROCEDURE obj_PlasticPropsFromInput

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

IF (isok .AND. obj%matchType .EQ. DP_MATCH_UNKNOWN) THEN
  isok = .FALSE.
  reason = "mohrCoulombMatch is not known; it should be outerCone, "// &
           "innerCone, planeStrain or none"
END IF

IF (PRESENT(msg)) msg = reason

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ValidateModel

!----------------------------------------------------------------------------
!                                                        GetTotalPlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalPlasticProps
IF (obj%matchType .EQ. DP_MATCH_NONE) THEN
  ans = DP_XI
ELSE
  ans = DP_PSI
END IF
END PROCEDURE obj_GetTotalPlasticProps

!----------------------------------------------------------------------------
!                                                          GetPlasticPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPlasticPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPlasticPropName()"
#endif

LOGICAL(LGT) :: isNone

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isNone = obj%matchType .EQ. DP_MATCH_NONE

SELECT CASE (indx)
CASE (DP_C)
  ans = "cohesion"
CASE (DP_H)
  ans = "cohesionHardeningModulus"
CASE (DP_PHI)
  ans = "frictionAngle"
  IF (isNone) ans = "eta"
CASE (DP_PSI)
  ans = "dilatancyAngle"
  IF (isNone) ans = "etaBar"
CASE (DP_XI)
  ans = ""
  IF (isNone) ans = "xi"
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetPlasticPropName

!----------------------------------------------------------------------------
!                                                            GetTotalInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInternal
ans = DP_TOTAL_INTERNAL
END PROCEDURE obj_GetTotalInternal

!----------------------------------------------------------------------------
!                                                             GetInternalName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInternalName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInternalName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (indx)
CASE (1)
  ans = "equivalentPlasticStrain"
CASE DEFAULT
  ans = ""
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInternalName

!----------------------------------------------------------------------------
!                                                        ValidatePlasticProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidatePlasticProps
REAL(DFP) :: eta, etaBar, xi
CHARACTER(:), ALLOCATABLE :: reason

reason = ""
CALL GetConeParam(obj%matchType, props, eta, etaBar, xi)

isok = xi .GT. math%zero .AND. props(DP_C) .GE. math%zero .AND. &
       eta .GE. math%zero .AND. etaBar .GE. math%zero
IF (.NOT. isok) THEN
  reason = "xi should be positive, and cohesion, eta, etaBar should be "// &
           "non-negative"
ELSE IF (props(DP_H) .LT. math%zero) THEN
  isok = .FALSE.
  reason = "softening is not supported"
END IF

IF (PRESENT(msg)) msg = reason
END PROCEDURE obj_ValidatePlasticProps

!----------------------------------------------------------------------------
!                                                          IsTangentSymmetric
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsTangentSymmetric
REAL(DFP) :: eta, etaBar, xi

CALL GetConeParam(obj%matchType, props(obj%GetElasticPropsSize() + 1:), &
                  eta, etaBar, xi)
ans = ABS(eta - etaBar) .LE. EPSILON(math%one) * MAX(ABS(eta), math%one)
END PROCEDURE obj_IsTangentSymmetric

!----------------------------------------------------------------------------
!                                                            GetYieldFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetYieldFunction
REAL(DFP) :: eta, etaBar, xi
INTEGER(I4B) :: ne

ne = obj%GetElasticPropsSize()
CALL GetConeParam(obj%matchType, props(ne + 1:), eta, etaBar, xi)
ans = VoigtStressNorm(VoigtDev(stress)) / math%sqrt_two + &
      eta * VoigtTrace(stress) / math%three - &
      xi * (props(ne + DP_C) + props(ne + DP_H) * internal(1))
END PROCEDURE obj_GetYieldFunction

!----------------------------------------------------------------------------
!                                                                GetConeParam
!----------------------------------------------------------------------------

MODULE PROCEDURE GetConeParam
REAL(DFP) :: dummy

IF (matchType .EQ. DP_MATCH_NONE) THEN
  eta = props(DP_ETA)
  etaBar = props(DP_ETABAR)
  xi = props(DP_XI)
ELSE
  CALL ConeParam(angle=props(DP_PHI), matchType=matchType, eta=eta, &
                 xi=xi)
  CALL ConeParam(angle=props(DP_PSI), matchType=matchType, eta=etaBar, &
                 xi=dummy)
END IF
END PROCEDURE GetConeParam

!----------------------------------------------------------------------------
!                                                                   ConeParam
!----------------------------------------------------------------------------

!> `eta` and `xi` of the cone that matches Mohr-Coulomb, with `angle` in
! degree and a `DP_MATCH_` code; zero for another code

PURE SUBROUTINE ConeParam(angle, matchType, eta, xi)
  REAL(DFP), INTENT(IN) :: angle
  INTEGER(I4B), INTENT(IN) :: matchType
  REAL(DFP), INTENT(OUT) :: eta
  REAL(DFP), INTENT(OUT) :: xi

  REAL(DFP) :: rad, sphi, cphi, tphi, denom

  rad = angle * math%pi / 180.0_DFP
  sphi = SIN(rad)
  cphi = COS(rad)
  tphi = TAN(rad)

  SELECT CASE (matchType)
  CASE (DP_MATCH_OUTER)
    denom = math%sqrt_three * (math%three - sphi)
    eta = math%six * sphi / denom
    xi = math%six * cphi / denom
  CASE (DP_MATCH_INNER)
    denom = math%sqrt_three * (math%three + sphi)
    eta = math%six * sphi / denom
    xi = math%six * cphi / denom
  CASE (DP_MATCH_PLANESTRAIN)
    denom = SQRT(math%nine + 12.0_DFP * tphi * tphi)
    eta = math%three * tphi / denom
    xi = math%three / denom
  CASE DEFAULT
    eta = math%zero
    xi = math%zero
  END SELECT
END SUBROUTINE ConeParam

END SUBMODULE GetMethods
