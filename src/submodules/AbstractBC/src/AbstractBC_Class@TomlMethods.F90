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

SUBMODULE(AbstractBC_Class) TomlMethods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: CHAR_LF
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_serialize
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractBC_Class@TomlMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL obj%DEALLOCATE()
obj%isInit = .TRUE.
obj%dom => dom
CALL ReadNameFromToml(obj=obj, table=table)
CALL ReadNodalValueTypeFromToml(obj=obj, table=table)
CALL ReadIsNormalFromToml(obj=obj, table=table)
CALL ReadIsTangentFromToml(obj=obj, table=table)
CALL ReadIdofFromToml(obj=obj, table=table)
CALL ReadIsUseExternalFromToml(obj=obj, table=table)
CALL ReadIsUserFunctionFromToml(obj=obj, table=table)
CALL ReadBoundaryFromToml(obj=obj, table=table, dom=dom)
CALL ReadUserFunctionFromToml(obj=obj, table=table)
! if .not. obj%isUserFunction, then we read nodalValueType
CALL ReadConstantNodalValueFromToml(obj=obj, table=table)
CALL ReadSpaceNodalValueFromToml(obj=obj, table=table)
CALL ReadTimeNodalValueFromToml(obj=obj, table=table)
CALL ReadSpaceTimeNodalValueFromToml(obj=obj, table=table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, STAT
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=.FALSE., &
              STAT=STAT)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
                  'following error occured while reading '// &
                  'the toml file :: cannot find ['//tomlName// &
                  '] table in config.')
#endif

isok = PRESENT(printToml)
IF (isok) isok = printToml
IF (isok) CALL Display(toml_serialize(node), "toml config = "//CHAR_LF)

CALL obj%ImportFromToml(table=node, dom=dom)

node => NULL()
DEALLOCATE (table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!                                                           ReadNameFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadNameFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadNameFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading name ...')
#endif

  CALL GetValue(table=table, key="name", VALUE=obj%name, &
                default_value=TypeBCOpt%name, origin=origin, STAT=STAT)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadNameFromToml

!----------------------------------------------------------------------------
!                                                           ReadIdofFromToml
!----------------------------------------------------------------------------

! Call it after isNormal and isTangent are read: the default is 0 when one
! of them is true

SUBROUTINE ReadIdofFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadIdofFromToml()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: origin, STAT, idof0

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading idof ...')
#endif

  idof0 = TypeBCOpt%idof
  IF (obj%isNormal .OR. obj%isTangent) idof0 = 0

  CALL GetValue(table=table, key="idof", VALUE=obj%idof, &
                default_value=idof0, origin=origin, STAT=STAT)

#ifdef DEBUG_VER
  isok = obj%idof .EQ. 0 .OR. .NOT. (obj%isNormal .OR. obj%isTangent)
  CALL AssertError1(isok, myName, &
                    'When isNormal or isTangent is true, idof should be '// &
                    '0, but it is '//ToString(obj%idof))
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadIdofFromToml

!----------------------------------------------------------------------------
!                                                  ReadNodalValueTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadNodalValueTypeFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadNodalValueTypeFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading nodalValueType ...')
#endif

  CALL GetValue(table=table, key="nodalValueType", VALUE=astr, &
                default_value=TypeBCOpt%nodalValueType_char, &
                origin=origin, STAT=STAT)

  obj%nodalValueType = TypeFieldOpt%ToNumber(astr%chars())
  astr = ''

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadNodalValueTypeFromToml

!----------------------------------------------------------------------------
!                                                        ReadIsNormalFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadIsNormalFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadIsNormalFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading isNormal ...')
#endif

  CALL GetValue(table=table, key="isNormal", VALUE=obj%isNormal, &
                default_value=TypeBCOpt%isNormal, origin=origin, STAT=STAT)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE ReadIsNormalFromToml

!----------------------------------------------------------------------------
!                                                       ReadIsTangentFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadIsTangentFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadIsTangentFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading isTangent ...')
#endif

  CALL GetValue(table=table, key="isTangent", VALUE=obj%isTangent, &
                default_value=TypeBCOpt%isTangent, origin=origin, STAT=STAT)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadIsTangentFromToml

!----------------------------------------------------------------------------
!                                                   ReadIsUseExternalFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadIsUseExternalFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadIsUseExternalFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading isUseExternal ...')
#endif

  CALL GetValue(table=table, key="isUseExternal", VALUE=obj%isUseExternal, &
                default_value=TypeBCOpt%isUseExternal, origin=origin, &
                STAT=STAT)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadIsUseExternalFromToml

!----------------------------------------------------------------------------
!                                                  ReadIsUserFunctionFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadIsUserFunctionFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadIsUserFunctionFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading isUserFunction ...')
#endif

  CALL GetValue( &
    table=table, key="isUserFunction", VALUE=obj%isUserFunction, &
    default_value=TypeBCOpt%isUserFunction, origin=origin, &
    STAT=STAT)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadIsUserFunctionFromToml

!----------------------------------------------------------------------------
!                                                        ReadBoundaryFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadBoundaryFromToml(obj, table, dom)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadBoundaryFromToml()"
  LOGICAL(LGT) :: isok
#endif

  INTEGER(I4B) :: origin, STAT
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading boundary ...')
#endif

  node => NULL()
  CALL toml_get(table, "boundary", node, origin=origin, requested=.FALSE., &
                STAT=STAT)

#ifdef DEBUG_VER
  isok = ASSOCIATED(node)
  CALL AssertError1(isok, myName, &
    'following error occured while reading &
  &the toml file :: cannot find [boundary] table in config.')
#endif

  CALL obj%boundary%ImportFromToml(table=node, dom=dom)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadBoundaryFromToml

!----------------------------------------------------------------------------
!                                                   ReadUserFunctionFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadUserFunctionFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadUserFunctionFromToml()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: origin, STAT
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (.NOT. obj%isUserFunction) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading function ...')
#endif

  node => NULL()
  CALL toml_get(table, "function", node, origin=origin, requested=.FALSE., &
                STAT=STAT)

#ifdef DEBUG_VER
  isok = ASSOCIATED(node)
  CALL AssertError1(isok, myName, &
  'following error occured while reading &
  &the toml file :: cannot find [function] table in config.')
#endif

  ALLOCATE (obj%func)
  CALL obj%func%ImportFromToml(table=node)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadUserFunctionFromToml

!----------------------------------------------------------------------------
!                                              ReadConstantNodalValueFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadConstantNodalValueFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadConstantNodalValueFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT
  REAL(DFP) :: areal
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading constant nodal value ...')
#endif

  IF (obj%isUserFunction) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  isok = obj%nodalValueType .EQ. fevaropt%constant

  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  CALL GetValue(table=table, key="value", VALUE=areal, &
                origin=origin, STAT=STAT, default_value=0.0_DFP, &
                isFound=isok)

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, &
    'value not found in toml file. It should be present if &
     &nodalValueType is Constant.')
#endif

  CALL obj%Set(constantnodalValue=areal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadConstantNodalValueFromToml

!----------------------------------------------------------------------------
!                                              ReadConstantNodalValueFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadSpaceNodalValueFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadSpaceNodalValueFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT
  REAL(DFP), ALLOCATABLE :: areal(:)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading space nodal value ...')
#endif

  IF (obj%isUserFunction) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  isok = obj%nodalValueType .EQ. fevaropt%space

  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  CALL GetValue(table=table, key="value", VALUE=areal, &
                origin=origin, STAT=STAT, isFound=isok)

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, 'nodalValueType is Space.&
       &obj%isUserFunction is False. So, value should be a vector of real &
       &numbers. You can specify a vector by directly giving the vector &
       &values. Otherwise, specify filename which contains vector values.')
#endif

  CALL obj%Set(spaceNodalValue=areal)

  IF (ALLOCATED(areal)) DEALLOCATE (areal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadSpaceNodalValueFromToml

!----------------------------------------------------------------------------
!                                                 ReadTimeNodalValueFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadTimeNodalValueFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadTimeNodalValueFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT
  REAL(DFP), ALLOCATABLE :: areal(:)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading time nodal value ...')
#endif

  IF (obj%isUserFunction) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  isok = obj%nodalValueType .EQ. fevaropt%time

  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  CALL GetValue(table=table, key="value", VALUE=areal, &
                origin=origin, STAT=STAT, isFound=isok)

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, 'nodalValueType is Time.&
       &obj%isUserFunction is False. So, value should be a vector of real &
       &numbers. You can specify a vector by directly giving the vector &
       &values. Otherwise, specify filename which contains vector values.')
#endif

  CALL obj%Set(timeNodalValue=areal)

  IF (ALLOCATED(areal)) DEALLOCATE (areal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadTimeNodalValueFromToml

!----------------------------------------------------------------------------
!                                             ReadSpaceTimeNodalValueFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadSpaceTimeNodalValueFromToml(obj, table)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadSpaceTimeNodalValueFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT
  REAL(DFP), ALLOCATABLE :: areal(:, :)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          'Reading spaceTime nodal value ...')
#endif

  IF (obj%isUserFunction) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  isok = obj%nodalValueType .EQ. fevaropt%spaceTime

  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  CALL GetValue(table=table, key="value", VALUE=areal, &
                origin=origin, STAT=STAT, isFound=isok)

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, 'nodalValueType is spaceTime.&
       &obj%isUserFunction is False. So, value should be a vector of real &
       &numbers. You can specify a vector by directly giving the vector &
       &values. Otherwise, specify filename which contains vector values.')
#endif

  CALL obj%Set(spaceTimeNodalValue=areal)

  IF (ALLOCATED(areal)) DEALLOCATE (areal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadSpaceTimeNodalValueFromToml

!----------------------------------------------------------------------------
!                                                      ImportConstBCFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportConstBCFromToml
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportConstBCFromToml()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL obj%DEALLOCATE()
obj%isInit = .TRUE.
obj%dom => dom
CALL ReadNameFromToml(obj=obj, table=table)
obj%nodalValueType = TypeFieldOpt%constant
CALL ReadIsNormalFromToml(obj=obj, table=table)
CALL ReadIsTangentFromToml(obj=obj, table=table)
CALL ReadIdofFromToml(obj=obj, table=table)
CALL ReadBoundaryFromToml(obj=obj, table=table, dom=dom)
CALL ReadConstantNodalValueFromToml(obj=obj, table=table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportConstBCFromToml

!----------------------------------------------------------------------------
!                                                       ImportZeroBCFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportZeroBCFromToml
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportZeroBCFromToml()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
isok = .NOT. table%has_key("value")
CALL AssertError1(isok, myName, &
                  'value should not be given for a zero boundary '// &
                  'condition.')
#endif

CALL obj%DEALLOCATE()
obj%isInit = .TRUE.
obj%dom => dom
CALL ReadNameFromToml(obj=obj, table=table)
obj%nodalValueType = TypeFieldOpt%constant
CALL ReadIsNormalFromToml(obj=obj, table=table)
CALL ReadIsTangentFromToml(obj=obj, table=table)
CALL ReadIdofFromToml(obj=obj, table=table)
CALL ReadBoundaryFromToml(obj=obj, table=table, dom=dom)
CALL obj%Set(constantNodalValue=0.0_DFP)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportZeroBCFromToml

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods
