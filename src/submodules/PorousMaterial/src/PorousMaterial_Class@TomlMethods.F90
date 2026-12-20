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

SUBMODULE(PorousMaterial_Class) TomlMethods
USE MeshSelection_Class, ONLY: MeshSelectionReallocate
USE Display_Method, ONLY: ToString
USE Display_Method, ONLY: Display
USE MaterialFactory, ONLY: PoroMechanicsModelFactory
USE MaterialFactory, ONLY: PorousMaterialFactory
USE CapillaryFactory, ONLY: CapillaryModelFactory
USE TomlUtility, ONLY: GetValue
USE tomlf, ONLY: toml_get => get_value
USE AbstractMaterial_Class, ONLY: AbstractMaterialImportFromToml
USE StringUtility, ONLY: StringDeallocate => DEALLOCATE
USE BaseType, ONLY: math => TypeMathOpt
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "PorousMaterial_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

CHARACTER(*), PARAMETER :: stressStrainModelKey = "stressStrainModel"
CHARACTER(*), PARAMETER :: capillaryModelKey = "capillaryModel"
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat
TYPE(String) :: astr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

CALL AbstractMaterialImportFromToml(obj=obj, table=table, region=region, &
                                    dom=dom)

! Get stressStrainModelKey
CALL GetValue(table=table, key=stressStrainModelKey, &
              VALUE=astr, default_value="NONE", origin=origin, &
              stat=stat, isFound=isok)

#ifdef DEBUG_VER
IF (.NOT. isok) THEN
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    stressStrainModelKey//' not found in toml file.')
END IF
#endif

! The following code is executed when stressStrainModel is found in
! the config file
IF (isok) THEN
  node => NULL()
  CALL toml_get(table, astr%chars(), node, &
                origin=origin, requested=math%no, stat=stat)

  IF (.NOT. ASSOCIATED(node)) THEN
    CALL e%RaiseError('PorousMaterial_Class::obj_ImportFromToml1() - '// &
                      '[CONFIG ERROR] :: '//stressStrainModelKey//' = '// &
                      astr//', but the material has no table '//astr//'.')
    RETURN
  END IF

  obj%stressStrainModel => PoroMechanicsModelFactory(astr%chars())
  IF (ASSOCIATED(obj%stressStrainModel)) THEN
    CALL obj%stressStrainModel%ImportFromToml(table=node)
  END IF
END IF

node => NULL()
astr = ""
isok = math%no

! Get capillaryModelKey
CALL GetValue(table=table, key=capillaryModelKey, &
              VALUE=astr, default_value="NONE", origin=origin, &
              stat=stat, isFound=isok)

#ifdef DEBUG_VER
IF (.NOT. isok) THEN
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    capillaryModelKey//' not found in toml file.')
END IF
#endif

! The following code is executed when capillaryModel is found in
! the config file
IF (isok) THEN
  node => NULL()
  CALL toml_get(table, astr%chars(), node, &
                origin=origin, requested=math%no, stat=stat)

  IF (.NOT. ASSOCIATED(node)) THEN
    CALL e%RaiseError('PorousMaterial_Class::obj_ImportFromToml1() - '// &
                      '[CONFIG ERROR] :: '//capillaryModelKey//' = '// &
                      astr//', but the material has no table '//astr//'.')
    RETURN
  END IF

  obj%capillaryModel => CapillaryModelFactory(astr%chars())
  IF (ASSOCIATED(obj%capillaryModel)) THEN
    CALL obj%capillaryModel%ImportFromToml(table=node)
  END IF
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
#endif

LOGICAL(LGT) :: isok
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat, ii, mysize
LOGICAL(LGT) :: isRegion

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isRegion = PRESENT(region)
mysize = SIZE(materialNames)

tsize = 0
DO ii = 1, mysize
  node => NULL()
  CALL toml_get(table, materialNames(ii)%chars(), node, &
                origin=origin, requested=math%no, stat=stat)

#ifdef DEBUG_VER
  ! a name without its sub-table is a user error
  IF (.NOT. ASSOCIATED(node)) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: cannot find the table of '// &
                      'materialName = '//materialNames(ii)%chars()// &
                      ' in the config file.')
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF
#endif

  isok = .NOT. ASSOCIATED(obj(ii)%ptr)
  IF (isok) ALLOCATE (obj(ii)%ptr)

  IF (isRegion) THEN
    isok = .NOT. ASSOCIATED(region(ii)%ptr)
    IF (isok) ALLOCATE (region(ii)%ptr)
    CALL obj(ii)%ptr%ImportFromToml(table=node, region=region(ii)%ptr, &
                                    dom=dom)
  ELSE
    CALL obj(ii)%ptr%ImportFromToml(table=node)
  END IF

  CALL obj(ii)%ptr%SetName(materialNames(ii)%chars())
  tsize = tsize + 1
END DO

node => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!                                                       ReadPropNamesFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE PorousMaterialNamesFromToml
! Internal variables
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "PorousMaterialNamesFromToml()"
#endif

INTEGER(I4B) :: origin, stat, ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                  'Reading porousMaterialNames ...')
#endif

isok = ALLOCATED(materialNames)
IF (isok) THEN
  tsize = SIZE(materialNames)
  DO ii = 1, tsize
    materialNames(ii) = ""
  END DO
  DEALLOCATE (materialNames)
END IF

CALL GetValue(table=table, key="porousMaterialNames", VALUE=materialNames, &
              origin=origin, stat=stat, isFound=isok)

#ifdef DEBUG_VER
CALL AssertError1(isok, myName, &
                 'Cannot find/read "porousMaterialNames" in the config file.')
#endif

#ifdef DEBUG_VER
isok = ALLOCATED(materialNames)
CALL AssertError1(isok, myName, &
                  'Could not allocate "materialNames" from the config file.')
#endif

tsize = SIZE(materialNames)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE PorousMaterialNamesFromToml

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml3()"
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat
LOGICAL(LGT) :: isok
TYPE(String), ALLOCATABLE :: materialNames(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=math%no, &
              stat=stat)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
      'following error occured while reading &
      &the toml file :: cannot find [' &
      //tomlName//"] table in config.")
#endif

CALL PorousMaterialNamesFromToml(table=node, materialNames=materialNames, &
                                 tsize=tsize)
CALL PorousMaterialReallocate(obj, tsize)

isok = PRESENT(region)
IF (isok) CALL MeshSelectionReallocate(region, tsize)

CALL PorousMaterialImportFromToml(obj=obj, table=node, &
                                  materialNames=materialNames, &
                                  tsize=tsize, region=region, dom=dom)

node => NULL()
DEALLOCATE (table)

CALL StringDeallocate(materialNames)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportFromToml3

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods
