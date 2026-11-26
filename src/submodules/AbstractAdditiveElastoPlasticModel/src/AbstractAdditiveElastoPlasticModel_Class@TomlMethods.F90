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
! summary: Toml methods of AbstractAdditiveElastoPlasticModel_

SUBMODULE(AbstractAdditiveElastoPlasticModel_Class) TomlMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractAdditiveElastoPlasticModel_Class@TomlMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                        ImportOptionFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportOptionFromToml
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportOptionFromToml()"
#endif

TYPE(String) :: astr
TYPE(LinearElasticModel_) :: linear
INTEGER(I4B) :: origin, stat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%UsesElasticModel()) THEN
  IF (ALLOCATED(obj%elastic)) DEALLOCATE (obj%elastic)

  CALL GetValue(table=table, key="elasticity", VALUE=astr, &
                default_value="isotropic", origin=origin, stat=stat)

  SELECT CASE (UpperCase(astr%chars()))
  CASE ("ISOTROPIC")
    CALL obj%SetElasticModel(linear)
  CASE DEFAULT
    ! the elastic model stays unset; ValidateModel reports it
#ifdef DEBUG_VER
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: elasticity = '//astr%chars()// &
                      ' is not known; it should be isotropic.')
#endif
  END SELECT

  IF (ALLOCATED(obj%elastic)) THEN
    CALL obj%elastic%ImportOptionFromToml(table=table)
  END IF
END IF

CALL obj%ImportOwnOptionFromToml(table=table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportOptionFromToml

!----------------------------------------------------------------------------
!                                                     ImportOwnOptionFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportOwnOptionFromToml
END PROCEDURE obj_ImportOwnOptionFromToml

END SUBMODULE TomlMethods
