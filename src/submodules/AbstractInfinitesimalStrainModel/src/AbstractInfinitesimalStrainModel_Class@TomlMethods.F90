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
! summary: Toml methods of AbstractInfinitesimalStrainModel_

SUBMODULE(AbstractInfinitesimalStrainModel_Class) TomlMethods
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractInfinitesimalStrainModel_Class@TomlMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

INTEGER(I4B) :: origin, stat, ii
LOGICAL(LGT) :: isok
TYPE(String) :: astr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, key="name", VALUE=astr, default_value="", &
              origin=origin, stat=stat)
CALL obj%SetName(astr%chars())

! the options first: the number of inputs may depend on them
CALL obj%ImportOptionFromToml(table=table)

DO ii = 1, obj%GetTotalInputs()
  CALL GetValue(table=table, key=obj%GetInputName(ii)//"Name", &
                VALUE=astr, default_value="", origin=origin, stat=stat, &
                isFound=isok)
  IF (.NOT. isok) astr = ""
  CALL obj%SetInputPropName(indx=ii, name=astr%chars())
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                        ImportOptionFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportOptionFromToml
END PROCEDURE obj_ImportOptionFromToml

END SUBMODULE TomlMethods
