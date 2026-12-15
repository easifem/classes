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
! summary: Toml methods of LinearElasticModel_

SUBMODULE(LinearElasticModel_Class) TomlMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LinearElasticModel_Class@TomlMethods"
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
INTEGER(I4B) :: origin, stat, elasticityType, symmetryAxis

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, key="elasticity", VALUE=astr, &
              default_value="isotropic", origin=origin, stat=stat)
elasticityType = ElasticityType_ToInteger(astr%chars())

CALL GetValue(table=table, key="symmetryAxis", VALUE=astr, &
              default_value="", origin=origin, stat=stat)
symmetryAxis = SymmetryAxis_ToInteger(astr%chars())

CALL obj%SetElasticityType(elasticityType=elasticityType, &
                           symmetryAxis=symmetryAxis)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportOptionFromToml

!----------------------------------------------------------------------------
!                                                    ElasticityType_ToInteger
!----------------------------------------------------------------------------

!> Code of `TypeElasticityOpt` of the value of the key `elasticity`, in
! any case; 0 for an unknown name

PURE FUNCTION ElasticityType_ToInteger(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B) :: ans

  SELECT CASE (UpperCase(name))
  CASE ("ISOTROPIC")
    ans = TypeElasticityOpt%isotropic
  CASE ("ORTHOTROPIC")
    ans = TypeElasticityOpt%orthotropic
  CASE ("TRANSVERSELYISOTROPIC")
    ans = TypeElasticityOpt%transIsotropic
  CASE ("ANISOTROPIC")
    ans = TypeElasticityOpt%anisotropic
  CASE DEFAULT
    ans = math%zero_i
  END SELECT
END FUNCTION ElasticityType_ToInteger

!----------------------------------------------------------------------------
!                                                      SymmetryAxis_ToInteger
!----------------------------------------------------------------------------

!> Axis 1, 2 or 3 of the value `"x"`, `"y"` or `"z"` of the key
! `symmetryAxis`, in any case; 0 for another value

PURE FUNCTION SymmetryAxis_ToInteger(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B) :: ans

  SELECT CASE (UpperCase(name))
  CASE ("X")
    ans = math%one_i
  CASE ("Y")
    ans = math%two_i
  CASE ("Z")
    ans = math%three_i
  CASE DEFAULT
    ans = math%zero_i
  END SELECT
END FUNCTION SymmetryAxis_ToInteger

END SUBMODULE TomlMethods
