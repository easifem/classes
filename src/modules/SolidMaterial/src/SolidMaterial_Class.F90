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

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Defines the class [[SolidMaterial_]] for solid materials
!
! This module defines [[SolidMaterial_]], a material that models the
! behavior of a solid.
! A material has a name, material properties and an optional
! stress-strain model.
!
! The module also provides these tools for vectors of materials.
!
! - `SolidMaterialPointer_` holds a pointer to a material.
! - `SolidMaterialDeallocate` and `SolidMaterialReallocate` free and
!   resize vectors of materials.
! - `AddSolidMaterial` and `GetSolidMaterialPointer` add a material to a
!   vector of pointers and get one back.
! - `SolidMaterialImportFromToml` and `SolidMaterialNamesFromToml` read
!   materials from a toml file.

MODULE SolidMaterial_Class
USE GlobalData, ONLY: I4B, LGT, DFP
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
USE HDF5File_Class, ONLY: HDF5File_
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE MeshSelection_Class, ONLY: MeshSelectionPointer_, MeshSelection_
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE

PRIVATE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "SolidMaterial_Class"
#endif

PUBLIC :: SolidMaterial_
PUBLIC :: SolidMaterialPointer_
PUBLIC :: SolidMaterialDeallocate
PUBLIC :: SolidMaterialReallocate
PUBLIC :: AddSolidMaterial
PUBLIC :: GetSolidMaterialPointer
PUBLIC :: TypeSolidMaterial
PUBLIC :: SolidMaterialImportFromToml
PUBLIC :: SolidMaterialNamesFromToml

!----------------------------------------------------------------------------
!                                                            SolidMaterial_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-01
! summary: Material that models the behavior of a solid
!
! `SolidMaterial_` extends `AbstractMaterial_`.
! It adds a pointer to a stress-strain model.
! The model is an object of a child class of `AbstractSolidMechanicsModel_`.
! `Deallocate` resets the model and nullifies the pointer.
!
! Use `Initiate` to set the name and create the model.
! Use `ImportFromToml1` or `Import` to read a material from a file.

TYPE, EXTENDS(AbstractMaterial_) :: SolidMaterial_
  CLASS(AbstractSolidMechanicsModel_), POINTER :: stressStrainModel => NULL()
    !! Stress-strain model of the solid, not associated if there is none
CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
    !! Sets the name and creates the stress-strain model
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
    !! Frees the material and its model
  FINAL :: obj_Final
    !! Calls `Deallocate` when the compiler finalizes the object

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
    !! Displays the material and its model

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
    !! Reads the material from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
    !! Writes the material to an HDF5 file

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
    !! Reads the material from a toml table

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetStressStrainModelPointer => &
    obj_GetStressStrainModelPointer
    !! Returns the pointer to the stress-strain model
END TYPE SolidMaterial_

!----------------------------------------------------------------------------
!                                                       TypeSolidMaterial
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant of type `SolidMaterial_` with default values
!
! Use it to get the default value of a `SolidMaterial_` object.

TYPE(SolidMaterial_), PARAMETER :: TypeSolidMaterial = SolidMaterial_()

!----------------------------------------------------------------------------
!                                                     SolidMaterialPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a `SolidMaterial_` object
!
! Fortran has no arrays of pointers.
! Use a vector of `SolidMaterialPointer_` to hold several materials.

TYPE :: SolidMaterialPointer_
  CLASS(SolidMaterial_), POINTER :: ptr => NULL()
    !! Pointer to the material
END TYPE SolidMaterialPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: Initiates a `SolidMaterial_` object with a name and a model
!
! Sets the name of the material.
! If `stressStrainModel` is present, it also creates the stress-strain
! model object and stores it in `obj%stressStrainModel`.
! If `stressStrainModel` is absent, it sets the name and nothing else.
!
! This routine does not initiate the model.
! Afterwards, get the model pointer and call `Initiate` on it.
!
! @warning
! Nullify `obj%stressStrainModel` before you call this routine.
! A debug build raises an error if the pointer still points to a model.
! @endwarning
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Initiate_test_1.F90)
!
! See also: [[obj_GetStressStrainModelPointer]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, name, stressStrainModel)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! The material to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! Name of the material
    CHARACTER(*), OPTIONAL, INTENT(IN) :: stressStrainModel
    !! Name of the child class of `AbstractSolidMechanicsModel_`.
    !! For example `LinearElasticModel`.
    !! If absent, the routine creates no model.
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Deallocates a `SolidMaterial_` object
!
! Frees the data of `obj`.
! If `obj%stressStrainModel` points to a model, it calls `Deallocate`
! on the model and nullifies the pointer.
!
! @warning
! The routine does not free the model object itself.
! The model memory stays allocated after the call.
! @endwarning
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]], [[Deallocate_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! The material to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE SolidMaterialDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE SolidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates an allocatable vector of `SolidMaterial_`
!
! Deallocates each entry of `obj`, then the vector itself.
! If `obj` is not allocated, it does nothing.
!
! Examples
!
! - [test 2](|classes|SolidMaterial/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(SolidMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! The vector to deallocate
  END SUBROUTINE Deallocate_Vector
END INTERFACE

INTERFACE SolidMaterialDeallocate
  MODULE PROCEDURE Deallocate_Vector
END INTERFACE SolidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Deallocates an allocatable vector of `SolidMaterialPointer_`
!
! For each entry of `obj` with an associated `ptr`, it deallocates the
! target and nullifies `ptr`.
! Then it deallocates the vector itself.
! If `obj` is not allocated, it does nothing.
!
! @warning
! The routine calls `Deallocate` on each target.
! It does not free the target objects themselves.
! @endwarning
!
! Examples
!
! - [test 2](|classes|SolidMaterial/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(SolidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! The vector to deallocate
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE

INTERFACE SolidMaterialDeallocate
  MODULE PROCEDURE Deallocate_Ptr_Vector
END INTERFACE SolidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Reallocates a vector of `SolidMaterial_` to size `tsize`
!
! If `obj` is not allocated, it allocates `obj` with `tsize` entries.
! If `obj` already has `tsize` entries, it does nothing.
! Otherwise, it deallocates `obj` and allocates it again with `tsize`
! entries.
!
! @note
! The old entries are not kept.
! @endnote
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Reallocate_test_1.F90)
!
! See also: [[Reallocate_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE Reallocate_Vector(obj, tsize)
    TYPE(SolidMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! The vector to reallocate
    INTEGER(I4B), INTENT(IN) :: tsize
    !! New size of the vector
  END SUBROUTINE Reallocate_Vector
END INTERFACE

INTERFACE SolidMaterialReallocate
  MODULE PROCEDURE Reallocate_Vector
END INTERFACE SolidMaterialReallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary: Reallocates a vector of `SolidMaterialPointer_` to size `tsize`
!
! If `obj` is not allocated, it allocates `obj` with `tsize` entries.
! If `obj` has a different size, it deallocates `obj` and allocates it
! again with `tsize` entries.
! In every case, it nullifies the `ptr` of each entry.
!
! @warning
! The targets of the old pointers are not deallocated.
! Call `SolidMaterialDeallocate` first to avoid a memory leak.
! @endwarning
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Reallocate_test_1.F90)
!
! See also: [[Reallocate_Vector]]

INTERFACE
  MODULE SUBROUTINE Reallocate_Ptr_Vector(obj, tsize)
    TYPE(SolidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! The vector to reallocate
    INTEGER(I4B), INTENT(IN) :: tsize
    !! New size of the vector
  END SUBROUTINE Reallocate_Ptr_Vector
END INTERFACE

INTERFACE SolidMaterialReallocate
  MODULE PROCEDURE Reallocate_Ptr_Vector
END INTERFACE SolidMaterialReallocate

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Finalizer of `SolidMaterial_`
!
! The compiler calls this routine when it destroys a `SolidMaterial_`
! object.
! It does the same as `obj%Deallocate()`.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(SolidMaterial_), INTENT(INOUT) :: obj
    !! The material to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                 AddSolidMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: Adds a solid material to a vector of `SolidMaterialPointer_`
!
! Creates the material named `materialName` and stores its pointer in
! `obj(materialNo)%ptr`.
! The material object comes from the solid material factory.
! If `materialName` is absent, `obj` is not changed.
!
! If both `region` and `solidMaterialToMesh` are present, it also sets
! `solidMaterialToMesh(materialNo)` to `region`.
!
! This routine does not initiate the new material.
! Afterwards, call `Initiate` on `obj(materialNo)%ptr`.
!
! @note
! Nullify `obj(materialNo)%ptr` before the call.
! A debug build raises an error if it still points to a material.
! @endnote
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/AddSolidMaterial_test_1.F90)
! - [test 2](|classes|SolidMaterial/examples/AddSolidMaterial_test_2.F90)
!
! See also: [[obj_GetSolidMaterialPointer]]

INTERFACE
  MODULE SUBROUTINE obj_AddSolidMaterial( &
    obj, tMaterials, materialNo, materialName, solidMaterialToMesh, &
    region)
    TYPE(SolidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! Vector of material pointers, `SIZE(obj) >= materialNo`
    INTEGER(I4B), INTENT(IN) :: tMaterials
    !! Total number of materials, `materialNo <= tMaterials`
    INTEGER(I4B), INTENT(IN) :: materialNo
    !! Index of the entry to set in `obj`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: materialName
    !! Name of the material, passed to the solid material factory.
    !! If absent, `obj` is not changed.
    TYPE(MeshSelection_), OPTIONAL, INTENT(IN) :: region
    !! Mesh region of the material.
    !! Used if `solidMaterialToMesh` is also present.
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: solidMaterialToMesh(:)
    !! Mesh region of each material.
    !! The routine copies `region` to entry `materialNo`.
  END SUBROUTINE obj_AddSolidMaterial
END INTERFACE

INTERFACE AddSolidMaterial
  MODULE PROCEDURE obj_AddSolidMaterial
END INTERFACE AddSolidMaterial

!----------------------------------------------------------------------------
!                                         GetSolidMaterialPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-08
! summary: Returns the pointer to the material number `materialNo`
!
! Returns `obj(materialNo)%ptr`.
! The result points to the stored material. It is not a copy.
!
! @note
! `materialNo` must not exceed `SIZE(obj)`. A debug build checks this.
! @endnote
!
! Returns:
!   ans : `CLASS(SolidMaterial_), POINTER` - the material pointer
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/GetSolidMaterialPointer_test_1.F90)
!
! See also: [[obj_AddSolidMaterial]]

INTERFACE
  MODULE FUNCTION obj_GetSolidMaterialPointer(obj, materialNo) RESULT(ans)
    TYPE(SolidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! Vector of material pointers
    INTEGER(I4B), INTENT(IN) :: materialNo
    !! Index of the entry, `1 <= materialNo <= SIZE(obj)`
    CLASS(SolidMaterial_), POINTER :: ans
    !! Pointer to `obj(materialNo)%ptr`
  END FUNCTION obj_GetSolidMaterialPointer
END INTERFACE

INTERFACE GetSolidMaterialPointer
  MODULE PROCEDURE obj_GetSolidMaterialPointer
END INTERFACE GetSolidMaterialPointer

!----------------------------------------------------------------------------
!                                     GetStressStrainModelPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-10
! summary: Returns the pointer to the stress-strain model of the material
!
! Returns `obj%stressStrainModel`.
! The result points to the stored model. It is not a copy.
! It is not associated if the material has no model.
!
! Returns:
!   ans : `CLASS(AbstractSolidMechanicsModel_), POINTER` - the model
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/GetStressStrainModelPointer_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetStressStrainModelPointer(obj) RESULT(ans)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! The material
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
    !! Pointer to `obj%stressStrainModel`
  END FUNCTION obj_GetStressStrainModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Reads a `SolidMaterial_` object from an HDF5 file
!
! Reads the common material data from `group`.
! If the file has the subgroup `group/stressStrainModel`, it creates the
! model named in `group/stressStrainModel/name` and reads it.
! Otherwise `obj` has no model.
!
! @warning
! The parent routine `AbstractMaterialImport` is work in progress.
! In debug builds it raises an error at the start.
! @endwarning
!
! See also: [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! The material to read
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! The HDF5 file, it must be open for reading
    CHARACTER(*), INTENT(IN) :: group
    !! Path of the group to read from
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Writes a `SolidMaterial_` object to an HDF5 file
!
! Writes the common material data into `group`.
! If `obj%stressStrainModel` points to a model, it writes the model into
! the subgroup `group/stressStrainModel`.
!
! @warning
! The parent routine `AbstractMaterialExport` is work in progress.
! In debug builds it raises an error at the start.
! @endwarning
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(SolidMaterial_), INTENT(IN) :: obj
    !! The material to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! The HDF5 file, it must be open for writing
    CHARACTER(*), INTENT(IN) :: group
    !! Path of the group to write into
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays the content of a `SolidMaterial_` object
!
! Displays the common material data.
! Then it displays whether `obj%stressStrainModel` points to a model.
! If so, it also displays the model.
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! The material to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! Unit number of the output, default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads a `SolidMaterial_` object from a toml table
!
! Deallocates `obj`, then reads the common material data from `table`.
! If `table` has the key `stressStrainModel`, its value names a
! sub-table.
! The routine creates the model of that name and reads it from the
! sub-table.
! If the key is absent, `obj` has no model.
!
! @note
! In a debug build, a missing sub-table raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, region, dom)
    CLASS(SolidMaterial_), INTENT(INOUT) :: obj
    !! The material to read
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table of the material
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: region
    !! Mesh region of the material
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! Domain to which the material belongs
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads a vector of materials from a toml table
!
! Reads one material for each name in `materialNames`.
! The table must hold a sub-table with the same name as each material.
!
! For entry `ii`, it does the following.
!
! 1. Allocates `obj(ii)%ptr` if it is not associated.
! 2. Allocates `region(ii)%ptr` if `region` is present and not associated.
! 3. Reads the material from the sub-table.
! 4. Sets the name of the material to `materialNames(ii)`.
!
! The output `tsize` counts the names found in the table.
!
! @note
! In a debug build, a missing sub-table raises an error.
! @endnote
!
! Examples
!
! - [test 2](|classes|SolidMaterial/examples/ImportFromToml_test_2.F90)
!
! See also: [[SolidMaterialNamesFromToml]], [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, table, materialNames, tsize, &
                                        region, dom)
    TYPE(SolidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! Materials to read, `SIZE(obj) >= SIZE(materialNames)`
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table that holds one sub-table for each material
    TYPE(String), INTENT(IN) :: materialNames(:)
    !! Names of the materials to read.
    !! The table has a sub-table with each of these names.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of names found in the table.
    !! If `tsize` is less than `SIZE(materialNames)`, some names
    !! were not found.
    TYPE(MeshSelectionPointer_), OPTIONAL, INTENT(INOUT) :: region(:)
    !! Mesh region of each material,
    !! `SIZE(region) >= SIZE(materialNames)`
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! Domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE SolidMaterialImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE SolidMaterialImportFromToml

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads a vector of materials from a table in a toml file
!
! Parses a toml file and finds the table named `tomlName`.
! It reads `solidMaterialNames` from that table.
! It then sizes `obj` to the number of names and reads each material.
! If `region` is present, it also reallocates `region` to that size.
!
! The toml source is `afile` if present, otherwise the file `filename`.
! The argument `printToml` is not used.
!
! See [[obj_ImportFromToml2]] for how it reads each material.
!
! Examples
!
! - [test 3](|classes|SolidMaterial/examples/ImportFromToml_test_3.F90)
!
! See also: [[SolidMaterialNamesFromToml]], [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml3(obj, tomlName, afile, filename, &
                                        printToml, tsize, region, dom)
    TYPE(SolidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Materials read from the table, `SIZE(obj) = tsize`
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the table that holds `solidMaterialNames`
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Text file that holds the toml data
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! Not used
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of materials, see [[obj_ImportFromToml2]]
    TYPE(MeshSelectionPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      region(:)
    !! Mesh region of each material, `SIZE(region) = tsize`
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! Domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE

INTERFACE SolidMaterialImportFromToml
  MODULE PROCEDURE obj_ImportFromToml3
END INTERFACE SolidMaterialImportFromToml

!----------------------------------------------------------------------------
!                                              ReadSolidMaterialNamesFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Reads the list of material names from a toml table
!
! Reads the key `solidMaterialNames` from `table`.
! It allocates `materialNames` and returns its size in `tsize`.
! It clears any old content of `materialNames` first.
!
! The key holds an array of strings:
!
! ```toml
! solidMaterialNames = ['solid1', 'solid2', 'solid3']
! ```
!
! To read a set of materials, do the following.
!
! 1. Call `SolidMaterialNamesFromToml` to get `materialNames` and `tsize`.
! 2. Allocate a vector of `SolidMaterialPointer_` of size `tsize`.
! 3. Call `SolidMaterialImportFromToml` to read the materials.
!
! @note
! In a debug build, a missing `solidMaterialNames` key raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|SolidMaterial/examples/SolidMaterialNamesFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE SolidMaterialNamesFromToml(table, materialNames, &
                                               tsize)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table that holds `solidMaterialNames`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: materialNames(:)
    !! Names of the materials read from the table
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Size of `materialNames`
  END SUBROUTINE SolidMaterialNamesFromToml
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SolidMaterial_Class
