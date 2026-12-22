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
! summary: Set methods of AdditiveCamClayModel_

SUBMODULE(AdditiveCamClayModel_Class) SetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AdditiveCamClayModel_Class@SetMethods"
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

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%yieldType = YieldType_ToInteger(yieldType)
obj%elasticityType = CC_ELASTIC_POISSON
IF (PRESENT(elasticity)) obj%elasticityType = Elasticity_ToInteger(elasticity)
obj%pc0Given = PRESENT(preconsolidationPressure)

#ifdef DEBUG_VER
isok = obj%yieldType .GT. 0 .AND. obj%elasticityType .GT. 0
CALL AssertError1(isok, myName, "yieldType should be modified or "// &
                  "original, and elasticity constantPoisson, "// &
                  "constantShear or hyperelastic.")
#endif

CALL obj%ReallocateDefaultProps()
props = obj%GetDefaultProps()
props(CC_LAMBDA) = compressionIndex
props(CC_KAPPA) = swellingIndex
props(CC_M) = M
props(CC_E0) = voidRatio
props(CC_NU) = 0.3_DFP
IF (PRESENT(poissonRatio)) props(CC_NU) = poissonRatio
props(CC_G0) = math%zero
IF (PRESENT(shearModulus)) props(CC_G0) = shearModulus
props(CC_ALPHA) = math%zero
IF (PRESENT(couplingCoefficient)) props(CC_ALPHA) = couplingCoefficient
props(CC_PREF) = referencePressure
props(CC_OCR) = math%one
IF (PRESENT(OCR)) props(CC_OCR) = OCR
props(CC_PC0) = math%zero
IF (PRESENT(preconsolidationPressure)) THEN
  props(CC_PC0) = preconsolidationPressure
END IF
props(CC_PMIN) = math%zero
IF (PRESENT(minimumPressure)) props(CC_PMIN) = minimumPressure
CALL obj%SetDefaultProps(props=props)
CALL obj%SetIsInitiated(math%yes)

#ifdef DEBUG_VER
CALL obj%ValidatePlasticProps(props=props, isok=isok, msg=msg)
CALL AssertError1(isok, myName, msg//".")
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetParam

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

CALL GetValue(table=table, key="name", VALUE=astr, default_value="", &
              origin=origin, stat=stat)
obj%yieldType = YieldType_ToInteger(astr%chars())

CALL GetValue(table=table, key="elasticity", VALUE=astr, &
              default_value="constantPoisson", origin=origin, stat=stat)
obj%elasticityType = Elasticity_ToInteger(astr%chars())

! the initial preconsolidation pressure is used if its property is named
CALL GetValue(table=table, key="preconsolidationPressureName", &
              VALUE=astr, default_value="", origin=origin, stat=stat, &
              isFound=obj%pc0Given)

CALL obj%SetIsInitiated(math%yes)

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

CALL hdf5%WRITE(dsetname=group//"/IntR0/yieldType", vals=obj%yieldType)
CALL hdf5%WRITE(dsetname=group//"/IntR0/elasticityType", &
                vals=obj%elasticityType)
CALL hdf5%WRITE(dsetname=group//"/BoolR0/pc0Given", vals=obj%pc0Given)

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

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%yieldType, group=group//"/IntR0", &
                    fieldname="yieldType", check=math%yes)
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%elasticityType, &
                    group=group//"/IntR0", fieldname="elasticityType", &
                    check=math%yes)
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%pc0Given, group=group//"/BoolR0", &
                    fieldname="pc0Given", check=math%yes)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportPlasticOption

!----------------------------------------------------------------------------
!                                                         YieldType_ToInteger
!----------------------------------------------------------------------------

!> `CC_YIELD_` code of a model name or yield type, in any case;
! `CC_YIELD_UNKNOWN` for an unknown name

PURE FUNCTION YieldType_ToInteger(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B) :: ans

  SELECT CASE (UpperCase(name))
  CASE ("MODIFIED", "MODIFIEDCAMCLAY", "MCC")
    ans = CC_YIELD_MODIFIED
  CASE ("ORIGINAL", "ORIGINALCAMCLAY", "OCC", "CAMCLAY")
    ans = CC_YIELD_ORIGINAL
  CASE DEFAULT
    ans = CC_YIELD_UNKNOWN
  END SELECT
END FUNCTION YieldType_ToInteger

!----------------------------------------------------------------------------
!                                                        Elasticity_ToInteger
!----------------------------------------------------------------------------

!> `CC_ELASTIC_` code of an elastic law, in any case;
! `CC_ELASTIC_UNKNOWN` for an unknown law

PURE FUNCTION Elasticity_ToInteger(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B) :: ans

  SELECT CASE (UpperCase(name))
  CASE ("CONSTANTPOISSON")
    ans = CC_ELASTIC_POISSON
  CASE ("CONSTANTSHEAR")
    ans = CC_ELASTIC_SHEAR
  CASE ("HYPERELASTIC")
    ans = CC_ELASTIC_HYPER
  CASE DEFAULT
    ans = CC_ELASTIC_UNKNOWN
  END SELECT
END FUNCTION Elasticity_ToInteger

!----------------------------------------------------------------------------
!                                                               Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
