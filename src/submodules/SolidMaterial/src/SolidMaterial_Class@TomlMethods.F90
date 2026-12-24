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

SUBMODULE(SolidMaterial_Class) TomlMethods
USE MeshSelection_Class, ONLY: MeshSelectionReallocate
USE Display_Method, ONLY: ToString, Display
USE MaterialFactory, ONLY: SolidMechanicsModelFactory
USE MaterialFactory, ONLY: SolidMaterialFactory
USE TomlUtility, ONLY: GetValue
USE tomlf, ONLY: toml_get => get_value
USE AbstractMaterial_Class, ONLY: AbstractMaterialImportFromToml
USE StringUtility, ONLY: StringDeallocate => DEALLOCATE

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat
TYPE(String) :: astr, modelName
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! AbstractMaterialImportFromToml calls obj%DEALLOCATE (also the model)
CALL AbstractMaterialImportFromToml(obj=obj, table=table, region=region, &
                                    dom=dom)

CALL GetValue(table=table, key="stressStrainModel", &
              VALUE=astr, default_value="NONE", origin=origin, &
              stat=stat, isFound=isok)

! If stressStrainModel not found in the config file
! then we simply return
IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
         'stressStrainModel not found in the config file. Nothing to import.')

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  node => NULL()
  astr = ""
  RETURN
END IF

! The following code is executed when stressStrainModel is found in
! the config file
! the value of stressStrainModel names the table of the model
node => NULL()
CALL toml_get(table, astr%chars(), node, &
              origin=origin, requested=.FALSE., stat=stat)

IF (.NOT. ASSOCIATED(node)) THEN
  CALL e%RaiseError('SolidMaterial_Class::obj_ImportFromToml1() - '// &
                    '[CONFIG ERROR] :: stressStrainModel = '//astr// &
                    ', but the material has no table '//astr//'.')
  astr = ""
  RETURN
END IF

! the key name of the table selects the model, the table name otherwise
CALL GetValue(table=node, key="name", VALUE=modelName, &
              default_value=astr%chars(), origin=origin, stat=stat)

obj%stressStrainModel => SolidMechanicsModelFactory(modelName%chars())
IF (ASSOCIATED(obj%stressStrainModel)) THEN
  CALL obj%stressStrainModel%ImportFromToml(table=node)
  CALL obj%CheckModelInputs()
END IF

node => NULL()
astr = ""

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
LOGICAL(LGT) :: isRegion, isKey

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isRegion = PRESENT(region)
mysize = SIZE(materialNames)

tsize = 0

#ifdef DEBUG_VER
! one entry of thickness and isPlaneStrain for each solid
isok = .TRUE.
IF (PRESENT(thickness)) isok = SIZE(thickness) .GE. mysize
IF (PRESENT(isPlaneStrain)) THEN
  isok = isok .AND. SIZE(isPlaneStrain) .GE. mysize
END IF
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: thickness and isPlaneStrain need '// &
                    'at least '//ToString(mysize)//' entries, one for '// &
                    'each name in materialNames.')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

DO ii = 1, mysize
  node => NULL()
  CALL toml_get(table, materialNames(ii)%chars(), node, origin=origin, &
                requested=.FALSE., stat=stat)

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

  ! the 2D settings of the region of the solid
  CALL ReadRegionKeys(table=node, ii=ii, thickness=thickness, &
                      isPlaneStrain=isPlaneStrain, isKey=isKey)
#ifdef DEBUG_VER
  CALL CheckRegionKeys(ii=ii, solidName=materialNames(ii)%chars(), &
                       isKey=isKey, dom=dom, thickness=thickness, &
                       isok=isok)
  IF (.NOT. isok) THEN
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF
#endif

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

MODULE PROCEDURE SolidMaterialNamesFromToml
! Internal variables
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "SolidMaterialNamesFromToml()"
#endif

INTEGER(I4B) :: origin, stat, ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                        'Reading solidMaterialNames ...')
#endif

isok = ALLOCATED(materialNames)
IF (isok) THEN
  tsize = SIZE(materialNames)
  DO ii = 1, tsize
    materialNames(ii) = ""
  END DO
  DEALLOCATE (materialNames)
END IF

CALL GetValue(table=table, key="solidMaterialNames", VALUE=materialNames, &
              origin=origin, stat=stat, isFound=isok)

#ifdef DEBUG_VER
CALL AssertError1(isok, myName, &
                  'Cannot find/read "solidMaterialNames" in the config file.')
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
END PROCEDURE SolidMaterialNamesFromToml

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml3()"
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat, ii
LOGICAL(LGT) :: isok
TYPE(String), ALLOCATABLE :: materialNames(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=.FALSE., &
              stat=stat)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
      'following error occured while reading the toml file :: cannot find [' &
                  //tomlName//"] table in config.")
#endif

CALL SolidMaterialNamesFromToml(table=node, materialNames=materialNames, &
                                tsize=tsize)
CALL SolidMaterialReallocate(obj, tsize)

isok = PRESENT(region)
IF (isok) CALL MeshSelectionReallocate(region, tsize)

CALL SolidMaterialImportFromToml(obj=obj, table=node, &
                                 materialNames=materialNames, &
                                 tsize=tsize, region=region, dom=dom, &
                                 thickness=thickness, &
                                 isPlaneStrain=isPlaneStrain)

node => NULL()
DEALLOCATE (table)

CALL StringDeallocate(materialNames)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportFromToml3

!----------------------------------------------------------------------------
!                                                             ReadRegionKeys
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-24
! summary: Read thickness and isPlaneStrain of the table of a solid
!
! Entry `ii` of `thickness` and of `isPlaneStrain` holds the default of
! the solid. It changes only if `table` has the key. `isKey` is true if
! the table has one of the two keys.

SUBROUTINE ReadRegionKeys(table, ii, thickness, isPlaneStrain, isKey)
  TYPE(toml_table), INTENT(INOUT) :: table
  !! table of the solid
  INTEGER(I4B), INTENT(IN) :: ii
  !! index of the solid in `thickness` and `isPlaneStrain`
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: thickness(:)
  !! thickness of each solid
  LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isPlaneStrain(:)
  !! plane strain flag of each solid
  LOGICAL(LGT), INTENT(OUT) :: isKey
  !! true if the table has `thickness` or `isPlaneStrain`

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadRegionKeys()"
#endif
  REAL(DFP) :: defaultThickness
  LOGICAL(LGT) :: defaultIsPlaneStrain, isFound
  INTEGER(I4B) :: origin, stat

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isKey = .FALSE.

  IF (PRESENT(thickness)) THEN
    defaultThickness = thickness(ii)
    CALL GetValue(table=table, key="thickness", VALUE=thickness(ii), &
                  default_value=defaultThickness, origin=origin, &
                  stat=stat, isFound=isFound)
    isKey = isFound
  END IF

  IF (PRESENT(isPlaneStrain)) THEN
    defaultIsPlaneStrain = isPlaneStrain(ii)
    CALL GetValue(table=table, key="isPlaneStrain", &
                  VALUE=isPlaneStrain(ii), &
                  default_value=defaultIsPlaneStrain, origin=origin, &
                  stat=stat, isFound=isFound)
    isKey = isKey .OR. isFound
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadRegionKeys

#ifdef DEBUG_VER
!----------------------------------------------------------------------------
!                                                            CheckRegionKeys
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-24
! summary: Check thickness and isPlaneStrain of a solid (debug build)
!
! The thickness of solid `ii` must be positive. If `dom` is present and
! the table of the solid has one of the keys, the domain must be 2D.
! Otherwise the routine raises an error and sets `isok` to false.

SUBROUTINE CheckRegionKeys(ii, solidName, isKey, dom, thickness, isok)
  INTEGER(I4B), INTENT(IN) :: ii
  !! index of the solid in `thickness`
  CHARACTER(*), INTENT(IN) :: solidName
  !! name of the solid, for the error messages
  LOGICAL(LGT), INTENT(IN) :: isKey
  !! true if the table of the solid has one of the keys
  CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
  !! domain of the solids
  REAL(DFP), OPTIONAL, INTENT(IN) :: thickness(:)
  !! thickness of each solid
  LOGICAL(LGT), INTENT(OUT) :: isok
  !! false after an error

  ! Internal variables
  CHARACTER(*), PARAMETER :: myName = "CheckRegionKeys()"

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')

  isok = .TRUE.

  IF (isKey .AND. PRESENT(dom)) THEN
    isok = dom%GetNSD() .EQ. 2
    IF (.NOT. isok) THEN
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[CONFIG ERROR] :: thickness and isPlaneStrain '// &
                        'of the solid '//solidName//' need a 2D '// &
                        'domain, but the domain is '// &
                        ToString(dom%GetNSD())//'D.')
      CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                              '[END] ')
      RETURN
    END IF
  END IF

  IF (PRESENT(thickness)) THEN
    isok = thickness(ii) .GT. 0.0_DFP
    IF (.NOT. isok) THEN
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[CONFIG ERROR] :: the thickness of the solid '// &
                        solidName//' must be positive, but it is '// &
                        ToString(thickness(ii))//'.')
      CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                              '[END] ')
      RETURN
    END IF
  END IF

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
END SUBROUTINE CheckRegionKeys
#endif

!----------------------------------------------------------------------------
!                                                             Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods
