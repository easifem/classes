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
! date: 2026-11-26
! summary: Set methods of AdditiveVonMisesModel_

SUBMODULE(AdditiveVonMisesModel_Class) SetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AdditiveVonMisesModel_Class@SetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                   SetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetParam()"
LOGICAL(LGT) :: isok
#endif

REAL(DFP) :: hiso, hkin
REAL(DFP), ALLOCATABLE :: props(:)
INTEGER(I4B) :: ne

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

hiso = math%zero
hkin = math%zero
IF (PRESENT(isoHardening)) hiso = isoHardening
IF (PRESENT(kinHardening)) hkin = kinHardening

#ifdef DEBUG_VER
isok = yieldStress .GT. math%zero
CALL AssertError1(isok, myName, "yieldStress should be positive.")

isok = hiso + hkin .GE. math%zero
CALL AssertError1(isok, myName, "softening is not supported.")
#endif

CALL obj%ReallocateDefaultProps()
props = obj%GetDefaultProps()
ne = obj%GetElasticPropsSize()
props(ne + VM_SY) = yieldStress
props(ne + VM_HISO) = hiso
props(ne + VM_HKIN) = hkin
CALL obj%SetDefaultProps(props=props)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetParam

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
