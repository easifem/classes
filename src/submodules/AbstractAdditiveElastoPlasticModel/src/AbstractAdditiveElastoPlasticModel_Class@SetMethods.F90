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
! summary: Set methods of AbstractAdditiveElastoPlasticModel_

SUBMODULE(AbstractAdditiveElastoPlasticModel_Class) SetMethods
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractAdditiveElastoPlasticModel_Class@SetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             SetElasticModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElasticModel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElasticModel()"
#endif

INTEGER(I4B) :: ne
REAL(DFP), ALLOCATABLE :: props(:), propsE(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (ALLOCATED(obj%elastic)) DEALLOCATE (obj%elastic)
ALLOCATE (obj%elastic, SOURCE=elastic)

! the default parameters of the elastic model become the elastic block
CALL obj%ReallocateDefaultProps()
props = obj%GetDefaultProps()
propsE = elastic%GetDefaultProps()
ne = obj%GetElasticPropsSize()
IF (SIZE(propsE) .EQ. ne) props(1:ne) = propsE(1:ne)
CALL obj%SetDefaultProps(props=props)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetElasticModel

END SUBMODULE SetMethods
