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
!

SUBMODULE(AbstractSolidMechanicsModel_Class) SetMethods
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractSolidMechanicsModel_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             SetPlaneStress
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetPlaneStress
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetPlaneStress()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isPStress = VALUE
! a 2D model is either plane stress or plane strain
IF (VALUE) obj%isPStrain = .FALSE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetPlaneStress

!----------------------------------------------------------------------------
!                                                             SetPlaneStrain
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetPlaneStrain
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetPlaneStrain()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isPStrain = VALUE
! a 2D model is either plane stress or plane strain
IF (VALUE) obj%isPStress = .FALSE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetPlaneStrain

END SUBMODULE SetMethods
