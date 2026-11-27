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
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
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

TYPE(LinearElasticModel_) :: linear

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the options of the elastic model (elasticity, symmetryAxis) set the
! size of its parameters, so they come before SetElasticModel; an unknown
! elasticity is reported by ValidateModel
IF (obj%UsesElasticModel()) THEN
  CALL linear%ImportOptionFromToml(table=table)
  CALL obj%SetElasticModel(linear)
END IF

CALL obj%ImportPlasticOptionFromToml(table=table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportOptionFromToml

!----------------------------------------------------------------------------
!                                                 ImportPlasticOptionFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportPlasticOptionFromToml
END PROCEDURE obj_ImportPlasticOptionFromToml

END SUBMODULE TomlMethods
