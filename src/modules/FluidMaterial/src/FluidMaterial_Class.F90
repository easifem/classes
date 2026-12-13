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
! date: 2021-10-02
! summary: Defines the class `FluidMaterial_` for fluid materials
!
! This module defines [[FluidMaterial_]]. It extends
! [[AbstractMaterial_]] with a pointer to a fluid mechanics model.
!
! The module also provides these helpers:
!
! - `FluidMaterialPointer_`, a wrapper for a pointer to a fluid material,
! - `AddFluidMaterial` and `GetFluidMaterialPointer` for vectors of
!   such pointers,
! - `FluidMaterialDeallocate` and `FluidMaterialReallocate` for vectors,
! - `FluidMaterialImportFromToml` and `FluidMaterialNamesFromToml` to
!   read several fluid materials from a toml file,
! - `FluidMaterialDisplay` to print a fluid material or a vector of them.

MODULE FluidMaterial_Class
USE GlobalData, ONLY: I4B, LGT, DFP
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
USE HDF5File_Class, ONLY: HDF5File_
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE MeshSelection_Class, ONLY: MeshSelectionPointer_, MeshSelection_
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE

PRIVATE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "FluidMaterial_Class"
#endif

PUBLIC :: FluidMaterial_
PUBLIC :: FluidMaterialPointer_
PUBLIC :: FluidMaterialDeallocate
PUBLIC :: FluidMaterialReallocate
PUBLIC :: AddFluidMaterial
PUBLIC :: GetFluidMaterialPointer
PUBLIC :: TypeFluidMaterial
PUBLIC :: FluidMaterialImportFromToml
PUBLIC :: FluidMaterialNamesFromToml
PUBLIC :: FluidMaterialDisplay

!----------------------------------------------------------------------------
!                                                            FluidMaterial_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-01
! summary: Material class for fluids
!
! `FluidMaterial_` is a child of [[AbstractMaterial_]]. It models the
! behavior of a fluid.
!
! Like any material, it has a name and a set of named properties.
! Examples are the mass density and the viscosity.
! It adds one component, `stressStrainModel`, which points to the fluid
! mechanics model of the material.
!
! Use `ImportFromToml` to read a fluid material from a toml file.
! The pointer is null until a model is created by `Initiate` or
! `ImportFromToml`.

TYPE, EXTENDS(AbstractMaterial_) :: FluidMaterial_
  CLASS(AbstractFluidMechanicsModel_), POINTER :: stressStrainModel => NULL()
    !! fluid mechanics model of the material, null by default
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the material and create its model
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data and reset the material
  FINAL :: obj_Final
  !! Finalizer, releases the data of the material

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the material and its model

  ! IO:
  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the material and its model from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the material and its model to an HDF5 file

  ! IO:
  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import the material from a toml table

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetStressStrainModelPointer => &
    obj_GetStressStrainModelPointer
  !! Get the pointer to the fluid mechanics model
END TYPE FluidMaterial_

!----------------------------------------------------------------------------
!                                                       TypeFluidMaterial
!----------------------------------------------------------------------------

TYPE(FluidMaterial_), PARAMETER :: TypeFluidMaterial = FluidMaterial_()
!! Constant fluid material with default values, for type inquiry

!----------------------------------------------------------------------------
!                                                     FluidMaterialPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a `FluidMaterial_` object
!
! Wraps a pointer to a fluid material, so you can build arrays of
! fluid material pointers.
! The pointer is null at the start.

TYPE :: FluidMaterialPointer_
  CLASS(FluidMaterial_), POINTER :: ptr => NULL()
  !! pointer to the fluid material, null by default
END TYPE FluidMaterialPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: Initiates a `FluidMaterial_` object
!
! This routine sets the name of the material.
! If `stressStrainModel` is present, it also creates a stress-strain
! model of that type and points `obj%stressStrainModel` to it.
! It uses the fluid mechanics model factory in `MaterialFactory`.
!
! The routine does not initiate the model.
! Get its pointer with `GetStressStrainModelPointer` and call `Initiate`
! on it.
!
! @note
! `obj%stressStrainModel` must not be associated.
! Nullify it before the call.
! The routine checks this only in debug builds.
! @endnote
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/Initiate_test_1.F90)
!
! See also: [[FluidMaterial_:GetStressStrainModelPointer]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, name, stressStrainModel)
    CLASS(FluidMaterial_), INTENT(INOUT) :: obj
    !! the object to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material
    CHARACTER(*), OPTIONAL, INTENT(IN) :: stressStrainModel
    !! name of the child class of `AbstractFluidMechanicsModel_`,
    !! for example `NewtonianFluidModel`.
    !! If absent, no model is created.
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Deallocates the data of a `FluidMaterial_` object
!
! This routine releases the data that the parent class holds.
! If `stressStrainModel` is associated, it calls `DEALLOCATE` on the
! model and nullifies the pointer.
!
! @warning
! The stress-strain model is deallocated too.
! Other pointers to the same model become invalid.
! @endwarning
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/Deallocate_test_1.F90)
!
! See also: [[FluidMaterial_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(FluidMaterial_), INTENT(INOUT) :: obj
    !! the object to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE FluidMaterialDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE FluidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocates a vector of `FluidMaterial_`
!
! This routine calls `DEALLOCATE` on each element of `obj`.
! Then it deallocates `obj`.
! If `obj` is not allocated, it does nothing.
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/Deallocate_test_1.F90)
!
! See also: [[FluidMaterial_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(FluidMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of fluid materials
  END SUBROUTINE Deallocate_Vector
END INTERFACE

INTERFACE FluidMaterialDeallocate
  MODULE PROCEDURE Deallocate_Vector
END INTERFACE FluidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocates a vector of `FluidMaterialPointer_`
!
! For each element of `obj` whose pointer is associated, this routine
! calls `DEALLOCATE` on the material and nullifies the pointer.
! Then it deallocates `obj`.
! If `obj` is not allocated, it does nothing.
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/Deallocate_test_1.F90)
!
! See also: [[FluidMaterial_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(FluidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of fluid material pointers
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE

INTERFACE FluidMaterialDeallocate
  MODULE PROCEDURE Deallocate_Ptr_Vector
END INTERFACE FluidMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Allocates a vector of `FluidMaterial_` of a given size
!
! 1. If `obj` is not allocated, it allocates `obj` with size `tsize`.
! 2. If `obj` already has size `tsize`, it does nothing.
! 3. Otherwise, it deallocates `obj` and allocates it again.
!
! @warning
! In case 3 the old materials are not reset first.
! Call `FluidMaterialDeallocate` first to free their models.
! @endwarning
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/Reallocate_test_1.F90)
!
! See also: [[FluidMaterial_:Reallocate_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE Reallocate_Vector(obj, tsize)
    TYPE(FluidMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of fluid materials
    INTEGER(I4B), INTENT(IN) :: tsize
    !! new size of `obj`
  END SUBROUTINE Reallocate_Vector
END INTERFACE

INTERFACE FluidMaterialReallocate
  MODULE PROCEDURE Reallocate_Vector
END INTERFACE FluidMaterialReallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Allocates a vector of `FluidMaterialPointer_` of a given size
!
! This routine gives `obj` the size `tsize` and nullifies every pointer.
!
! 1. If `obj` is not allocated, it allocates `obj` with size `tsize`.
! 2. If `obj` already has size `tsize`, it only nullifies the pointers.
! 3. Otherwise, it deallocates `obj` and allocates it again.
!
! @warning
! The routine nullifies the pointers but does not deallocate the
! materials they point to.
! Call `FluidMaterialDeallocate` first to free them.
! @endwarning
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/Reallocate_test_1.F90)
!
! See also: [[FluidMaterial_:Reallocate_Vector]]

INTERFACE
  MODULE SUBROUTINE Reallocate_Ptr_Vector(obj, tsize)
    TYPE(FluidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of fluid material pointers
    INTEGER(I4B), INTENT(IN) :: tsize
    !! new size of `obj`
  END SUBROUTINE Reallocate_Ptr_Vector
END INTERFACE

INTERFACE FluidMaterialReallocate
  MODULE PROCEDURE Reallocate_Ptr_Vector
END INTERFACE FluidMaterialReallocate

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Finalizer of `FluidMaterial_`
!
! The compiler calls this routine when a `FluidMaterial_` object is
! destroyed.
! It calls `DEALLOCATE` on the object.
!
! See also: [[FluidMaterial_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(FluidMaterial_), INTENT(INOUT) :: obj
    !! the object to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                 AddFluidMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary:  Adds a fluid material to a vector of `FluidMaterialPointer_`
!
! This routine does two optional things.
!
! 1. If `region` and `FluidMaterialToMesh` are both present, it sets
!    `FluidMaterialToMesh(materialNo) = region`.
! 2. If `materialName` is present, it creates a fluid material of that
!    name and points `obj(materialNo)%ptr` to it.
!
! The routine does not initiate `obj(materialNo)%ptr`.
! Call `Initiate` on it afterwards.
!
! @note
! `obj(materialNo)%ptr` must not be associated when `materialName` is
! present.
! The routine checks this only in debug builds.
! @endnote
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/AddFluidMaterial_test_1.F90)
!
! See also: [[FluidMaterial_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_AddFluidMaterial( &
    obj, tMaterials, materialNo, materialName, FluidMaterialToMesh, &
    region)
    TYPE(FluidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! vector of fluid material pointers
    INTEGER(I4B), INTENT(IN) :: tMaterials
    !! total number of materials
    INTEGER(I4B), INTENT(IN) :: materialNo
    !! index of the material to add, at most `tMaterials`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: materialName
    !! name of the material type, for example the name of a
    !! child class of `FluidMaterial_`
    TYPE(MeshSelection_), OPTIONAL, INTENT(IN) :: region
    !! mesh region of the material, used with `FluidMaterialToMesh`
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: FluidMaterialToMesh(:)
    !! region of each material, `FluidMaterialToMesh(materialNo)`
    !! is set to `region`
  END SUBROUTINE obj_AddFluidMaterial
END INTERFACE

INTERFACE AddFluidMaterial
  MODULE PROCEDURE obj_AddFluidMaterial
END INTERFACE AddFluidMaterial

!----------------------------------------------------------------------------
!                                         GetFluidMaterialPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-08
! summary:  Returns the pointer to one fluid material of a vector
!
! This function returns `obj(materialNo)%ptr`.
! The result is not associated if that material was never added.
!
! @note
! `materialNo` must not exceed `SIZE(obj)`.
! The routine checks this only in debug builds.
! @endnote
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/GetFluidMaterialPointer_test_1.F90)
!
! See also: [[FluidMaterial_:AddFluidMaterial]]

INTERFACE
  MODULE FUNCTION obj_GetFluidMaterialPointer(obj, materialNo) RESULT(ans)
    TYPE(FluidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! vector of fluid material pointers
    INTEGER(I4B), INTENT(IN) :: materialNo
    !! index of the material, 1 to `SIZE(obj)`
    CLASS(FluidMaterial_), POINTER :: ans
    !! pointer to `obj(materialNo)%ptr`
  END FUNCTION obj_GetFluidMaterialPointer
END INTERFACE

INTERFACE GetFluidMaterialPointer
  MODULE PROCEDURE obj_GetFluidMaterialPointer
END INTERFACE GetFluidMaterialPointer

!----------------------------------------------------------------------------
!                                     GetStressStrainModelPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-10
! summary: Returns the pointer to the stress-strain model of the material
!
! This function returns `obj%stressStrainModel`.
! The result is not associated if the model was never created.
! The function does not copy the model.
! Changes made through the pointer change the model inside `obj`.
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/GetStressStrainModelPointer_test_1.F90)
!
! See also: [[FluidMaterial_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetStressStrainModelPointer(obj) RESULT(ans)
    CLASS(FluidMaterial_), INTENT(IN) :: obj
    !! the fluid material
    CLASS(AbstractFluidMechanicsModel_), POINTER :: ans
    !! pointer to `obj%stressStrainModel`
  END FUNCTION obj_GetStressStrainModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Imports the fluid material from an HDF5 file
!
! This routine reads the material data from the HDF5 group `group`.
! It does the following steps.
!
! 1. It reads the data of [[AbstractMaterial_]].
! 2. If the group `group/stressStrainModel` does not exist, it stops.
!    The model of `obj` stays as it was.
! 3. Otherwise it reads the model name from `group/stressStrainModel/name`.
! 4. It creates the model of that name and points `obj%stressStrainModel`
!    to it.
! 5. It reads the data of the model from `group/stressStrainModel`.
!
! @note
! Call `DEALLOCATE` on an initiated `obj` first.
! In debug builds, the routine raises an error if the dataset
! `group/stressStrainModel/name` is missing.
! @endnote
!
! @warning
! The import of [[AbstractMaterial_]] is work in progress. In debug
! builds it raises an error at the start.
! @endwarning
!
! See also: [[FluidMaterial_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(FluidMaterial_), INTENT(INOUT) :: obj
    !! the fluid material to fill
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the HDF5 group that holds the material
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Exports the fluid material to an HDF5 file
!
! This routine writes the material data to the HDF5 group `group`.
! It does the following steps.
!
! 1. It writes the data of [[AbstractMaterial_]].
! 2. If `obj%stressStrainModel` is associated, it writes the model to
!    the group `group/stressStrainModel`.
!
! @warning
! The export of [[AbstractMaterial_]] is work in progress. In debug
! builds it raises an error at the start.
! @endwarning
!
! See also: [[FluidMaterial_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(FluidMaterial_), INTENT(IN) :: obj
    !! the fluid material to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the HDF5 group that receives the material
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays a fluid material
!
! This routine prints the data of [[AbstractMaterial_]] under the
! message `msg`.
! It then prints whether `obj%stressStrainModel` is associated.
! If it is, the routine also prints the model.
!
! The generic name `FluidMaterialDisplay` also accepts a vector of
! `FluidMaterial_` and a vector of `FluidMaterialPointer_`.
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/Display_test_1.F90)
!
! See also: [[obj_Display_Vector]], [[obj_Display_Ptr_Vector]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(FluidMaterial_), INTENT(INOUT) :: obj
    !! the fluid material to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

INTERFACE FluidMaterialDisplay
  MODULE PROCEDURE obj_Display
END INTERFACE FluidMaterialDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays a vector of fluid materials
!
! This routine prints each fluid material of `obj`.
! The message of entry `i` is `msg` followed by `(i): `.
! The generic name is `FluidMaterialDisplay`.
!
! Examples
!
! - [test 2](|classes|FluidMaterial/examples/Display_test_2.F90)
!
! See also: [[obj_Display]], [[obj_Display_Ptr_Vector]]

INTERFACE FluidMaterialDisplay
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(FluidMaterial_), INTENT(INOUT) :: obj(:)
    !! the fluid materials to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before each entry
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display_Vector
END INTERFACE FluidMaterialDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays a vector of fluid material pointers
!
! This routine first prints `msg`.
! For each entry `i` of `obj`, it then prints whether `obj(i)%ptr` is
! associated.
! If it is, the routine also prints the fluid material, with the message
! `msg` followed by `(i): `.
! The generic name is `FluidMaterialDisplay`.
!
! Examples
!
! - [test 2](|classes|FluidMaterial/examples/Display_test_2.F90)
!
! See also: [[obj_Display]], [[obj_Display_Vector]]

INTERFACE FluidMaterialDisplay
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(FluidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! the fluid material pointers to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file, default is the screen
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE FluidMaterialDisplay

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Reads one fluid material from a toml table
!
! This routine deallocates `obj` and then reads the material from
! `table`. It does the following steps.
!
! 1. It reads the name, the properties and the region, as
!    [[AbstractMaterial_]] does.
! 2. It looks for the key `stressStrainModel` in `table`.
!    If the key is missing, it stops. `obj%stressStrainModel` stays null.
! 3. It reads the model name from that key.
!    It creates a model of that name and points `obj%stressStrainModel`
!    to it.
! 4. It reads the data of the model from the sub-table of `table`
!    that has the same name as the model.
!
! In a debug build, the routine raises an error if that sub-table is
! missing.
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml2]], [[obj_ImportFromToml3]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, region, dom)
    CLASS(FluidMaterial_), INTENT(INOUT) :: obj
    !! the fluid material to fill
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the material
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: region
    !! mesh region of the material, read from the sub-table `region`
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain to which the material belongs
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Reads several fluid materials from a toml table
!
! This routine reads one fluid material for each name in `materialNames`.
! The generic name is `FluidMaterialImportFromToml`.
!
! For entry `ii` of `materialNames`, it does the following steps.
!
! 1. It looks for the sub-table of `table` with that name.
! 2. It allocates `obj(ii)%ptr` if it is not associated.
! 3. It reads the material from the sub-table, as
!    [[FluidMaterial_:ImportFromToml1]] does.
!    If `region` is present, it allocates `region(ii)%ptr` when needed
!    and reads the region into it.
! 4. It sets the name of the material to `materialNames(ii)`.
!
! @note
! `obj` must be allocated before the call, with at least
! `SIZE(materialNames)` entries.
! The same holds for `region`, if present.
! In debug builds, the routine raises an error when a sub-table is
! missing.
! @endnote
!
! Examples
!
! - [test 2](|classes|FluidMaterial/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml3]], [[FluidMaterialNamesFromToml]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, table, materialNames, tsize, &
                                        region, dom)
    TYPE(FluidMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! fluid materials to fill, `SIZE(obj)` at least
    !! `SIZE(materialNames)`
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds one sub-table per material name
    TYPE(String), INTENT(IN) :: materialNames(:)
    !! names of the sub-tables to read, one per material
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of sub-tables found in `table`
    !! If it equals `SIZE(materialNames)`, every material was found
    TYPE(MeshSelectionPointer_), OPTIONAL, INTENT(INOUT) :: region(:)
    !! mesh region of each material, `SIZE(region)` at least
    !! `SIZE(materialNames)`
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE FluidMaterialImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE FluidMaterialImportFromToml

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Reads several fluid materials from a toml file
!
! This routine reads all fluid materials of a toml file.
! The generic name is `FluidMaterialImportFromToml`.
!
! It does the following steps.
!
! 1. It opens the toml file, given by `afile` or `filename`.
! 2. It looks for the table `tomlName` in the file.
! 3. It reads the key `fluidMaterialNames` of that table.
!    The key lists the names of the materials.
! 4. It reallocates `obj` to one entry per name.
!    If `region` is present, it reallocates `region` in the same way.
! 5. It reads each material from the sub-table that has its name.
!
! @note
! In debug builds, the routine raises an error if the table `tomlName`
! is missing.
! @endnote
!
! Examples
!
! - [test 3](|classes|FluidMaterial/examples/ImportFromToml_test_3.F90)
!
! See also: [[obj_ImportFromToml2]], [[FluidMaterialNamesFromToml]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml3(obj, tomlName, afile, filename, &
                                        printToml, tsize, region, dom)
    TYPE(FluidMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! fluid materials read from the file
    !! The routine reallocates it to `tsize` entries
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the materials
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file to read the toml data from
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! not used by this routine
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of material names found in the table
    TYPE(MeshSelectionPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      region(:)
    !! mesh region of each material
    !! The routine reallocates it to `tsize` entries
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE

INTERFACE FluidMaterialImportFromToml
  MODULE PROCEDURE obj_ImportFromToml3
END INTERFACE FluidMaterialImportFromToml

!----------------------------------------------------------------------------
!                                              ReadFluidMaterialNamesFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary:  Reads the names of the fluid materials from a toml table
!
! This routine reads the key `fluidMaterialNames` of `table`.
! The key holds a list of strings, one name for each fluid material.
! The routine reallocates `materialNames` and returns its size in `tsize`.
!
! The toml table looks like this.
!
! ```toml
! fluidMaterialNames = ["fluid1", "fluid2", "fluid3"]
! # one sub-table for each name
! ```
!
! To read the materials of such a table, do the following steps.
!
! 1. Call `FluidMaterialNamesFromToml` to get `materialNames` and `tsize`.
! 2. Allocate `obj(tsize)`, and `region(tsize)` if you need the regions.
! 3. Call `FluidMaterialImportFromToml` with `obj`, `table`,
!    `materialNames` and `tsize`.
!
! @note
! In debug builds, the routine raises an error if the key is missing.
! @endnote
!
! Examples
!
! - [test 1](|classes|FluidMaterial/examples/FluidMaterialNamesFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml2]], [[obj_ImportFromToml3]]

INTERFACE
  MODULE SUBROUTINE FluidMaterialNamesFromToml(table, materialNames, &
                                               tsize)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the key `fluidMaterialNames`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: materialNames(:)
    !! names read from the table
    !! The routine reallocates it, so the old content is lost
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of names, equal to `SIZE(materialNames)`
  END SUBROUTINE FluidMaterialNamesFromToml
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FluidMaterial_Class
