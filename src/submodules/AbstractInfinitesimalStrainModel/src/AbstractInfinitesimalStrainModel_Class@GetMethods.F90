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
! date: 2026-11-23
! summary: Get methods of AbstractInfinitesimalStrainModel_

SUBMODULE(AbstractInfinitesimalStrainModel_Class) GetMethods
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractInfinitesimalStrainModel_Class@GetMethods"
#endif

CONTAINS
!----------------------------------------------------------------------------
!                                                             GetDefaultProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDefaultProps
IF (ALLOCATED(obj%defaultProps)) THEN
  ans = obj%defaultProps
ELSE
  CALL Reallocate(ans, math%zero_i)
END IF
END PROCEDURE obj_GetDefaultProps

!----------------------------------------------------------------------------
!                                                            GetDefaultProps_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDefaultProps_
tsize = 0
IF (.NOT. ALLOCATED(obj%defaultProps)) RETURN
tsize = SIZE(obj%defaultProps)
ans(1:tsize) = obj%defaultProps(1:tsize)
END PROCEDURE obj_GetDefaultProps_

!----------------------------------------------------------------------------
!                                                          IsTangentSymmetric
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsTangentSymmetric
ans = math%yes
END PROCEDURE obj_IsTangentSymmetric

!----------------------------------------------------------------------------
!                                                        IsElasticityConstant
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElasticityConstant
ans = math%yes
END PROCEDURE obj_IsElasticityConstant

!----------------------------------------------------------------------------
!                                                         GetElasticTangentAt
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticTangentAt
CALL obj%GetElasticTangent(props=props, Ce=Ce)
END PROCEDURE obj_GetElasticTangentAt

!----------------------------------------------------------------------------
!                                                        IsStressLikeInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsStressLikeInternal
ans = math%no
END PROCEDURE obj_IsStressLikeInternal

!----------------------------------------------------------------------------
!                                                                   IsPlastic
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsPlastic
ans = math%no
END PROCEDURE obj_IsPlastic

!----------------------------------------------------------------------------
!                                                        GetPlasticStrainSize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPlasticStrainSize
ans = math%zero_i
IF (obj%IsPlastic()) ans = TypeInfinitesimalStrainModelOpt%nPlasticStrain
END PROCEDURE obj_GetPlasticStrainSize

!----------------------------------------------------------------------------
!                                                          InitializeInternal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitializeInternal
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_InitializeInternal()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

info = TypeInfinitesimalStrainModelOpt%elastic

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_InitializeInternal

!----------------------------------------------------------------------------
!                                                               ValidateProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateProps
REAL(DFP) :: KK, GG

CALL obj%GetReferenceElasticParam(props=props, bulkModulus=KK, &
                                  shearModulus=GG)

isok = .TRUE.
IF (KK .LE. math%zero .OR. GG .LE. math%zero) THEN
  isok = .FALSE.
END IF

IF (.NOT. PRESENT(msg)) RETURN
msg = ""
IF (.NOT. isok) msg = "the bulk modulus or the shear modulus is not positive"
END PROCEDURE obj_ValidateProps

!----------------------------------------------------------------------------
!                                                               ValidateModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateModel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ValidateModel()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = math%yes
IF (PRESENT(msg)) msg = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ValidateModel

!----------------------------------------------------------------------------
!                                                              GetTotalInputs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInputs
ans = obj%GetTotalProps()
END PROCEDURE obj_GetTotalInputs

!----------------------------------------------------------------------------
!                                                                GetInputSize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInputSize
ans = math%zero_i
IF (indx .GE. 1 .AND. indx .LE. obj%GetTotalInputs()) ans = math%one_i
END PROCEDURE obj_GetInputSize

!----------------------------------------------------------------------------
!                                                         GetTotalInputValues
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInputValues
INTEGER(I4B) :: ii

ans = math%zero_i
DO ii = 1, obj%GetTotalInputs()
  ans = ans + obj%GetInputSize(ii)
END DO
END PROCEDURE obj_GetTotalInputValues

!----------------------------------------------------------------------------
!                                                                GetInputName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInputName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInputName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%GetPropName(indx)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInputName

!----------------------------------------------------------------------------
!                                                             IsInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInputRequired
ans = math%no
END PROCEDURE obj_IsInputRequired

!----------------------------------------------------------------------------
!                                                                 IsInputUsed
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInputUsed
ans = math%no
IF (indx .GE. 1 .AND. indx .LE. SIZE(isGiven)) ans = isGiven(indx)
END PROCEDURE obj_IsInputUsed

!----------------------------------------------------------------------------
!                                                            GetInputPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInputPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInputPropName()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = ""
isok = ALLOCATED(obj%inputPropName)
IF (isok) isok = indx .GE. 1 .AND. indx .LE. SIZE(obj%inputPropName)
IF (isok) ans = obj%inputPropName(indx)%chars()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInputPropName

!----------------------------------------------------------------------------
!                                                              PropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PropsFromInput
INTEGER(I4B) :: ii, jj, np, iv

np = obj%GetTotalProps()
props(1:np) = math%zero

! the values of the inputs in order; zeros for an input not given
iv = 0
ii_loop: DO ii = 1, obj%GetTotalInputs()
  DO jj = 1, obj%GetInputSize(ii)
    iv = iv + 1
    IF (iv .GT. np) EXIT ii_loop
    IF (isGiven(ii)) props(iv) = vals(iv)
  END DO
END DO ii_loop

isok = math%yes
IF (PRESENT(msg)) msg = ""
END PROCEDURE obj_PropsFromInput

!----------------------------------------------------------------------------
!                                                            GetYieldFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetYieldFunction
ans = math%minus_one
END PROCEDURE obj_GetYieldFunction

!----------------------------------------------------------------------------
!                                                                 GetDataSize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDataSize
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetDataSize()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%GetTotalProps()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetDataSize

!----------------------------------------------------------------------------
!                                                                     GetData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%GetDefaultProps_(ans=DATA, tsize=tsize)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetData

!----------------------------------------------------------------------------
!                                                                  UpdateData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_UpdateData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_UpdateData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%GetData(DATA=DATA, tsize=tsize)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_UpdateData

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
