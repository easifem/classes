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

SUBMODULE(LCVStfemAlgorithm2_Class) TomlMethods
USE TomlUtility, ONLY: GetValue

#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
#endif

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "LCVStfemAlgorithm2_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: stat, origin

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! resets the object and reads scalingOpt
CALL obj%AbstractStfemAlgorithm2_%ImportFromToml(table=table)

CALL GetValue(table=table, key="alpha", VALUE=obj%alpha, &
              default_value=math%one, origin=origin, stat=stat)

#ifdef DEBUG_VER
isok = (obj%alpha .GE. math%zero) .AND. (obj%alpha .LE. math%one)
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: alpha = '//ToString(obj%alpha)// &
                    ' is not in [0, 1], alpha = 1 is used')
  obj%alpha = math%one
END IF

CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

END SUBMODULE TomlMethods
