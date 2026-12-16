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
! summary: Elastic tangent of a point of AbstractAdditiveElastoPlasticModel_
!
! The point methods give the elastic tangent and related values from the
! elastic block of `props`; the elastic model computes them.

SUBMODULE(AbstractAdditiveElastoPlasticModel_Class) TangentMethods
USE BaseType, ONLY: math => TypeMathOpt
IMPLICIT NONE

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

END SUBMODULE TangentMethods
