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
! summary: Set methods of AdditiveMohrCoulombModel_

SUBMODULE(AdditiveMohrCoulombModel_Class) SetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AdditiveMohrCoulombModel_Class@SetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    SetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetParam()"
LOGICAL(LGT) :: isok
CHARACTER(:), ALLOCATABLE :: msg
#endif

REAL(DFP), ALLOCATABLE :: props(:)
INTEGER(I4B) :: ne

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%ReallocateDefaultProps()
props = obj%GetDefaultProps()
ne = obj%GetElasticPropsSize()
props(ne + MC_C) = cohesion
props(ne + MC_H) = math%zero
IF (PRESENT(hardening)) props(ne + MC_H) = hardening
props(ne + MC_PHI) = frictionAngle
props(ne + MC_PSI) = frictionAngle
IF (PRESENT(dilatancyAngle)) props(ne + MC_PSI) = dilatancyAngle
CALL obj%SetDefaultProps(props=props)

#ifdef DEBUG_VER
CALL obj%ValidatePlasticProps(props=props(ne + 1:), isok=isok, msg=msg)
CALL AssertError1(isok, myName, msg//".")
#endif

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
