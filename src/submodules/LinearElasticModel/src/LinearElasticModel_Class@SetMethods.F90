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
! summary: Set methods of LinearElasticModel_

SUBMODULE(LinearElasticModel_Class) SetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LinearElasticModel_Class@SetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             SetElasticParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElasticParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElasticParam()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: KK, GG

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = youngsModulus .GT. math%zero .AND. poissonRatio .GT. &
       math%minus_one .AND. poissonRatio .LT. math%half

CALL AssertError1(isok, myName, &
                  "youngsModulus should be positive and poissonRatio "// &
                  "should be in (-1, 0.5).")
#endif

GG = youngsModulus / (math%two * (math%one + poissonRatio))
KK = youngsModulus / (math%three * (math%one - math%two * poissonRatio))
CALL obj%SetBulkShearModulus(bulkModulus=KK, shearModulus=GG)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetElasticParam

!----------------------------------------------------------------------------
!                                                         SetBulkShearModulus
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetBulkShearModulus
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetBulkShearModulus()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: props(2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%elasticityType .EQ. TypeElasticityOpt%isotropic
CALL AssertError1(isok, myName, "the elasticity type should be isotropic.")
#endif

props(TypeElasticityOpt%indxBulkModulus) = bulkModulus
props(TypeElasticityOpt%indxShearModulus) = shearModulus
CALL obj%SetDefaultProps(props=props)
CALL obj%SetIsInitiated(math%yes)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetBulkShearModulus

!----------------------------------------------------------------------------
!                                                           SetElasticityType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElasticityType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElasticityType()"
#endif

LOGICAL(LGT) :: isNew
REAL(DFP), ALLOCATABLE :: props(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isNew = elasticityType .NE. obj%elasticityType
obj%elasticityType = elasticityType
obj%symmetryAxis = math%zero_i
IF (PRESENT(symmetryAxis)) obj%symmetryAxis = symmetryAxis

! the parameters of another type have another meaning
IF (isNew) THEN
  CALL Reallocate(props, obj%GetTotalProps())
  CALL obj%SetDefaultProps(props=props)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetElasticityType

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
