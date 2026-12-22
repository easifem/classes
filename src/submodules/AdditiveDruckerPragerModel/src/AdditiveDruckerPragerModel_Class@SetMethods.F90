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
! summary: Set methods of AdditiveDruckerPragerModel_

SUBMODULE(AdditiveDruckerPragerModel_Class) SetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AdditiveDruckerPragerModel_Class@SetMethods"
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

obj%matchType = DP_MATCH_NONE
CALL obj%ReallocateDefaultProps()
props = obj%GetDefaultProps()
ne = obj%GetElasticPropsSize()
props(ne + DP_C) = cohesion
props(ne + DP_H) = math%zero
IF (PRESENT(hardening)) props(ne + DP_H) = hardening
props(ne + DP_ETA) = eta
props(ne + DP_ETABAR) = etaBar
props(ne + DP_XI) = xi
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
!                                                               SetAngleParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetAngleParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetAngleParam()"
LOGICAL(LGT) :: isok
CHARACTER(:), ALLOCATABLE :: msg
#endif

REAL(DFP), ALLOCATABLE :: props(:)
INTEGER(I4B) :: ne

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%matchType = MatchType_ToInteger(matchType)

#ifdef DEBUG_VER
isok = obj%matchType .GT. DP_MATCH_NONE
CALL AssertError1(isok, myName, "matchType should be outerCone, "// &
                  "innerCone or planeStrain.")
#endif

CALL obj%ReallocateDefaultProps()
props = obj%GetDefaultProps()
ne = obj%GetElasticPropsSize()
props(ne + DP_C) = cohesion
props(ne + DP_H) = math%zero
IF (PRESENT(hardening)) props(ne + DP_H) = hardening
props(ne + DP_PHI) = frictionAngle
props(ne + DP_PSI) = frictionAngle
IF (PRESENT(dilatancyAngle)) props(ne + DP_PSI) = dilatancyAngle
CALL obj%SetDefaultProps(props=props)

#ifdef DEBUG_VER
CALL obj%ValidatePlasticProps(props=props(ne + 1:), isok=isok, msg=msg)
CALL AssertError1(isok, myName, msg//".")
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetAngleParam

!----------------------------------------------------------------------------
!                                                 ImportPlasticOptionFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportPlasticOptionFromToml
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportPlasticOptionFromToml()"
#endif

INTEGER(I4B) :: origin, stat
TYPE(String) :: astr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, key="mohrCoulombMatch", VALUE=astr, &
              default_value="outerCone", origin=origin, stat=stat)
obj%matchType = MatchType_ToInteger(astr%chars())

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportPlasticOptionFromToml

!----------------------------------------------------------------------------
!                                                         ExportPlasticOption
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ExportPlasticOption
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ExportPlasticOption()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL hdf5%WRITE(dsetname=group//"/IntR0/matchType", vals=obj%matchType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ExportPlasticOption

!----------------------------------------------------------------------------
!                                                         ImportPlasticOption
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportPlasticOption
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportPlasticOption()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%matchType, group=group//"/IntR0", &
                    fieldname="matchType", check=math%yes)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportPlasticOption

!----------------------------------------------------------------------------
!                                                         MatchType_ToInteger
!----------------------------------------------------------------------------

!> `DP_MATCH_` code of a value of `mohrCoulombMatch`, in any case;
! `DP_MATCH_UNKNOWN` for an unknown value

PURE FUNCTION MatchType_ToInteger(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B) :: ans

  SELECT CASE (UpperCase(name))
  CASE ("OUTERCONE")
    ans = DP_MATCH_OUTER
  CASE ("INNERCONE")
    ans = DP_MATCH_INNER
  CASE ("PLANESTRAIN")
    ans = DP_MATCH_PLANESTRAIN
  CASE ("NONE")
    ans = DP_MATCH_NONE
  CASE DEFAULT
    ans = DP_MATCH_UNKNOWN
  END SELECT
END FUNCTION MatchType_ToInteger

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
