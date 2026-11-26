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
! date: 2026-11-25
! summary: Elastic methods of AbstractAdditiveElastoPlasticModel_

SUBMODULE(AbstractAdditiveElastoPlasticModel_Class) ElasticMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractAdditiveElastoPlasticModel_Class@ElasticMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           GetElasticTangent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticTangent
INTEGER(I4B) :: ne

IF (.NOT. ALLOCATED(obj%elastic)) THEN
  Ce = math%zero
  RETURN
END IF
ne = obj%elastic%GetTotalProps()
CALL obj%elastic%GetElasticTangent(props=props(1:ne), Ce=Ce)
END PROCEDURE obj_GetElasticTangent

!----------------------------------------------------------------------------
!                                                        GetElasticCompliance
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticCompliance
INTEGER(I4B) :: ne

IF (.NOT. ALLOCATED(obj%elastic)) THEN
  invCe = math%zero
  RETURN
END IF
ne = obj%elastic%GetTotalProps()
CALL obj%elastic%GetElasticCompliance(props=props(1:ne), invCe=invCe)
END PROCEDURE obj_GetElasticCompliance

!----------------------------------------------------------------------------
!                                                         GetElasticTangentAt
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticTangentAt
INTEGER(I4B) :: ne

IF (.NOT. ALLOCATED(obj%elastic)) THEN
  Ce = math%zero
  RETURN
END IF
ne = obj%elastic%GetTotalProps()
! the internal variables belong to this model, not to the elastic model
CALL obj%elastic%GetElasticTangentAt(props=props(1:ne), stress=stress, &
                                     internal=internal(1:0), Ce=Ce)
END PROCEDURE obj_GetElasticTangentAt

!----------------------------------------------------------------------------
!                                                    GetReferenceElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetReferenceElasticParam
INTEGER(I4B) :: ne

bulkModulus = math%zero
shearModulus = math%zero
IF (.NOT. ALLOCATED(obj%elastic)) RETURN
ne = obj%elastic%GetTotalProps()
CALL obj%elastic%GetReferenceElasticParam(props=props(1:ne), &
                                          bulkModulus=bulkModulus, &
                                          shearModulus=shearModulus)
END PROCEDURE obj_GetReferenceElasticParam

!----------------------------------------------------------------------------
!                                                        IsElasticityConstant
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElasticityConstant
ans = math%yes
IF (ALLOCATED(obj%elastic)) ans = obj%elastic%IsElasticityConstant()
END PROCEDURE obj_IsElasticityConstant

!----------------------------------------------------------------------------
!                                                             GetElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElasticParam()"
#endif

CLASS(AbstractInfinitesimalStrainElasticModel_), ALLOCATABLE :: elastic

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (.NOT. ALLOCATED(obj%elastic)) RETURN
CALL CopyElastic(obj, elastic)
CALL elastic%GetElasticParam( &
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

CLASS(AbstractInfinitesimalStrainElasticModel_), ALLOCATABLE :: elastic

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nrow = 0
ncol = 0
IF (.NOT. ALLOCATED(obj%elastic)) RETURN
CALL CopyElastic(obj, elastic)
CALL elastic%GetC(C=C, nrow=nrow, ncol=ncol)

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

CLASS(AbstractInfinitesimalStrainElasticModel_), ALLOCATABLE :: elastic

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nrow = 0
ncol = 0
IF (.NOT. ALLOCATED(obj%elastic)) RETURN
CALL CopyElastic(obj, elastic)
CALL elastic%GetInvC(invC=invC, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInvC

!----------------------------------------------------------------------------
!                                                           GetElasticityType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticityType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElasticityType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = math%zero_i
IF (ALLOCATED(obj%elastic)) ans = obj%elastic%GetElasticityType()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElasticityType

!----------------------------------------------------------------------------
!                                                                 CopyElastic
!----------------------------------------------------------------------------

!> Copy of the elastic model with the elastic block of the default
! parameters and the plane flags of `obj`. A setter of a plane flag cannot
! pass the flag on to the elastic model, because the setters are
! `NON_OVERRIDABLE`.

SUBROUTINE CopyElastic(obj, elastic)
  CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
  CLASS(AbstractInfinitesimalStrainElasticModel_), ALLOCATABLE, &
    INTENT(INOUT) :: elastic

  INTEGER(I4B) :: ne
  REAL(DFP), ALLOCATABLE :: props(:)

  ALLOCATE (elastic, SOURCE=obj%elastic)
  ne = obj%elastic%GetTotalProps()
  props = obj%GetDefaultProps()
  IF (SIZE(props) .GE. ne) CALL elastic%SetDefaultProps(props=props(1:ne))
  CALL elastic%SetPlaneStrain(obj%isPlaneStrain())
  CALL elastic%SetPlaneStress(obj%isPlaneStress())
END SUBROUTINE CopyElastic

END SUBMODULE ElasticMethods
