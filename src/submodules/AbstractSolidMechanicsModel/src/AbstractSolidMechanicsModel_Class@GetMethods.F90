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

SUBMODULE(AbstractSolidMechanicsModel_Class) GetMethods
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractSolidMechanicsModel_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             isPlaneStress
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_isPlaneStress
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_isPlaneStress()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isPStress

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_isPlaneStress

!----------------------------------------------------------------------------
!                                                            isPlaneStrain
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_isPlaneStrain
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_isPlaneStrain()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isPStrain

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_isPlaneStrain

END SUBMODULE GetMethods
