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

SUBMODULE(PorousMaterial_Class) HDFMethods
USE AbstractMaterial_Class, ONLY: AbstractMaterialExport
USE AbstractMaterial_Class, ONLY: AbstractMaterialImport
USE BaseType, ONLY: math => TypeMathOpt
USE CapillaryFactory, ONLY: CapillaryModelFactory
USE CapillaryFactory, ONLY: GetCapillaryModelName
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE MaterialFactory, ONLY: GetSolidMechanicsModelName
USE MaterialFactory, ONLY: PoroMechanicsModelFactory
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "PorousMaterial_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

TYPE(String) :: astr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the material owns its models: this also frees the old ones
CALL obj%DEALLOCATE()

CALL AbstractMaterialImport(obj=obj, hdf5=hdf5, group=group)

isok = hdf5%PathExists(group//"/stressStrainModel")
IF (isok) THEN
  CALL HDF5ReadScalar( &
    hdf5=hdf5, VALUE=astr, group=group//"/stressStrainModel/StringR0", &
    fieldname="className", check=math%yes)
  obj%stressStrainModel => PoroMechanicsModelFactory(astr%chars())
  CALL obj%stressStrainModel%IMPORT( &
    hdf5=hdf5, group=group//"/stressStrainModel")
END IF

isok = hdf5%PathExists(group//"/capillaryModel")
IF (isok) THEN
  CALL HDF5ReadScalar( &
    hdf5=hdf5, VALUE=astr, group=group//"/capillaryModel/StringR0", &
    fieldname="className", check=math%yes)
  obj%capillaryModel => CapillaryModelFactory(astr%chars())
  CALL obj%capillaryModel%IMPORT(hdf5=hdf5, group=group//"/capillaryModel")
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
#endif

TYPE(String) :: astr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractMaterialExport(obj=obj, hdf5=hdf5, group=group)

! the class name tells Import which model to create
isok = ASSOCIATED(obj%stressStrainModel)
IF (isok) THEN
  astr = GetSolidMechanicsModelName(obj%stressStrainModel)
  CALL hdf5%WRITE( &
    dsetname=group//"/stressStrainModel/StringR0/className", vals=astr)
  CALL obj%stressStrainModel%Export( &
    hdf5=hdf5, group=group//"/stressStrainModel")
END IF

isok = ASSOCIATED(obj%capillaryModel)
IF (isok) THEN
  astr = GetCapillaryModelName(obj%capillaryModel)
  CALL hdf5%WRITE( &
    dsetname=group//"/capillaryModel/StringR0/className", vals=astr)
  CALL obj%capillaryModel%Export(hdf5=hdf5, group=group//"/capillaryModel")
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

END SUBMODULE HDFMethods
