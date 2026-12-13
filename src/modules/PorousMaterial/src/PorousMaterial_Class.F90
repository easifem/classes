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
! summary: Defines the class [[PorousMaterial_]] for porous materials
!
! This module defines [[PorousMaterial_]], which models a porous material
! and its behavior.
! A porous material holds a pointer to a stress-strain model and a
! pointer to a capillary model.
!
! The module also provides the pointer type [[PorousMaterialPointer_]]
! and the routines that handle vectors of porous materials.
! These routines deallocate, display, add and read the materials.

MODULE PorousMaterial_Class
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
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
IMPLICIT NONE
PRIVATE

PUBLIC :: PorousMaterial_
PUBLIC :: PorousMaterialPointer_
PUBLIC :: PorousMaterialDeallocate
PUBLIC :: PorousMaterialReallocate
PUBLIC :: AddPorousMaterial
PUBLIC :: GetPorousMaterialPointer
PUBLIC :: TypePorousMaterial
PUBLIC :: PorousMaterialImportFromToml
PUBLIC :: PorousMaterialNamesFromToml
PUBLIC :: PorousMaterialDisplay

!----------------------------------------------------------------------------
!                                                            PorousMaterial_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-01
! summary: Material model of a porous medium
!
! `PorousMaterial_` is a child of [[AbstractMaterial_]].
! It models the behavior of a porous medium.
! It adds two components to the parent: a stress-strain model and a
! capillary model.
! Both are pointers and are null at first.
! [[PorousMaterial_:obj_Initiate]] can create them.
!
! The type has a finalizer that calls `DEALLOCATE`.
! `DEALLOCATE` deallocates the data of the two models and nullifies
! the pointers.

TYPE, EXTENDS(AbstractMaterial_) :: PorousMaterial_
  CLASS(AbstractSolidMechanicsModel_), POINTER :: stressStrainModel => NULL()
  !! stress-strain model of the porous medium
  CLASS(AbstractCapillaryModel_), POINTER :: capillaryModel => NULL()
  !! capillary model of the porous medium
CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiates the material with a name and optional models
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocates the material and its models
  FINAL :: obj_Final

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the material

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Reads the material from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Writes the material to an HDF5 file

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Reads the material from a TOML table

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetStressStrainModelPointer => &
    obj_GetStressStrainModelPointer
  !! Returns the pointer `stressStrainModel`
  PROCEDURE, PUBLIC, PASS(obj) :: GetCapillaryModelPointer => &
    obj_GetCapillaryModelPointer
  !! Returns the pointer `capillaryModel`
  PROCEDURE, PUBLIC, PASS(obj) :: IsCapillaryModelAssociated => &
    obj_IsCapillaryModelAssociated
  !! Returns `.TRUE.` if `capillaryModel` points to a model
END TYPE PorousMaterial_

!----------------------------------------------------------------------------
!                                                         TypePorousMaterial
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant of type [[PorousMaterial_]]
!
! `TypePorousMaterial` is a `PorousMaterial_` object with default
! components.
! It is a parameter, so it cannot change.

TYPE(PorousMaterial_), PARAMETER :: TypePorousMaterial = PorousMaterial_()

!----------------------------------------------------------------------------
!                                                     PorousMaterialPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a [[PorousMaterial_]]
!
! Fortran cannot make an array of pointers directly.
! Use an array of `PorousMaterialPointer_` instead.
! Each entry holds one pointer in its component `ptr`.
! The pointer is null at first.

TYPE :: PorousMaterialPointer_
  CLASS(PorousMaterial_), POINTER :: ptr => NULL()
  !! pointer to a porous material
END TYPE PorousMaterialPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: Initiates a porous material with a name and optional models
!
! Sets the name of the material.
! If `stressStrainModel` is present, it creates the stress-strain model
! and stores its pointer in `obj%stressStrainModel`.
! If `capillaryModel` is present, it creates the capillary model and
! stores its pointer in `obj%capillaryModel`.
!
! The routine creates the models but does not initiate them.
! After the call, get the model pointer and call `Initiate` on it.
!
! @note
! Both model pointers of `obj` must be null before the call.
! If you used `obj` before, call `DEALLOCATE` first.
! In a debug build, an associated pointer raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Initiate_test_1.F90)
!
! See also: [[PorousMaterial_:obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, name, stressStrainModel, &
                                 capillaryModel)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material to initiate
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material
    CHARACTER(*), OPTIONAL, INTENT(IN) :: stressStrainModel
    !! name of the stress-strain model class, for example
    !! `LinearPoroElasticModel`; if absent, the routine creates no model
    CHARACTER(*), OPTIONAL, INTENT(IN) :: capillaryModel
    !! name of the capillary model class, for example
    !! `VanGenuchtenMualem`; if absent, the routine creates no model
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                          Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Deallocates a porous material and its models
!
! Resets the material data, such as the name.
! If `obj%stressStrainModel` points to a model, it deallocates the model
! and nullifies the pointer.
! It does the same for the capillary model.
!
! @warning
! The routine deallocates the data of the models that
! `obj%stressStrainModel` and `obj%capillaryModel` point to.
! Other pointers to these models then see empty models.
! The routine does not free the memory of the model objects.
! @endwarning
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Deallocate_test_1.F90)

INTERFACE PorousMaterialDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE PorousMaterialDeallocate

!----------------------------------------------------------------------------
!                                          Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Finalizer of `PorousMaterial_`
!
! The compiler calls this routine to finalize a `PorousMaterial_`
! object.
! It calls `DEALLOCATE` on `obj`.
!
! See also: [[PorousMaterial_:obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocates a vector of porous materials
!
! Calls `DEALLOCATE` on each entry, then deallocates `obj`.
! Does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Deallocate_test_2.F90)
!
! See also: [[PorousMaterial_:obj_Deallocate]]

INTERFACE PorousMaterialDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(PorousMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of porous materials
  END SUBROUTINE Deallocate_Vector
END INTERFACE PorousMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocates a vector of porous material pointers
!
! For each entry with an associated `ptr`, it calls `DEALLOCATE` on
! the material and nullifies `ptr`.
! Then it deallocates `obj`.
! Does nothing if `obj` is not allocated.
!
! @note
! It frees the data of each material. It does not free the memory of
! the material itself.
! @endnote
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Deallocate_test_2.F90)
!
! See also: [[PorousMaterial_:obj_Deallocate]]

INTERFACE PorousMaterialDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(PorousMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers to porous materials
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE PorousMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Gives a vector of porous materials the size `tsize`
!
! If `obj` is not allocated, it allocates `obj` with size `tsize`.
! If `obj` already has size `tsize`, it keeps the entries unchanged.
! Otherwise it deallocates `obj` and allocates it again with size
! `tsize`.
!
! @warning
! When the size changes, the routine drops the old entries.
! The routine does not call `DEALLOCATE` on them first.
! @endwarning
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Reallocate_test_1.F90)
!
! See also: [[PorousMaterial_:Deallocate_Vector]]

INTERFACE PorousMaterialReallocate
  MODULE SUBROUTINE Reallocate_Vector(obj, tsize)
    TYPE(PorousMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of porous materials
    INTEGER(I4B), INTENT(IN) :: tsize
    !! new size of `obj`
  END SUBROUTINE Reallocate_Vector
END INTERFACE PorousMaterialReallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Gives a vector of porous material pointers the size `tsize`
!
! If `obj` is not allocated, it allocates `obj` with size `tsize`.
! If `obj` already has size `tsize`, it nullifies every `ptr`.
! Otherwise it deallocates `obj`, allocates it again with size `tsize`
! and nullifies every `ptr`.
!
! @warning
! The routine nullifies the pointers and does nothing more.
! It does not deallocate the materials they point to.
! @endwarning
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Reallocate_test_1.F90)
!
! See also: [[PorousMaterial_:Deallocate_Ptr_Vector]]

INTERFACE PorousMaterialReallocate
  MODULE SUBROUTINE Reallocate_Ptr_Vector(obj, tsize)
    TYPE(PorousMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of pointers to porous materials
    INTEGER(I4B), INTENT(IN) :: tsize
    !! new size of `obj`
  END SUBROUTINE Reallocate_Ptr_Vector
END INTERFACE PorousMaterialReallocate

!----------------------------------------------------------------------------
!                                                          Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Reads a porous material from an HDF5 file
!
! Reads the material data, such as the name, from `group`.
! If the file has no `stressStrainModel` entry under `group`, the
! routine stops there.
! Otherwise it reads the name of the model, creates a model of that
! class, and reads the model data from `group/stressStrainModel`.
! It then stores the model pointer in `obj%stressStrainModel`.
!
! @note
! The routine does not read `obj%capillaryModel`.
! @endnote

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material to read
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file to read from
    CHARACTER(*), INTENT(IN) :: group
    !! path of the HDF5 group that holds the material
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Writes a porous material to an HDF5 file
!
! Writes the material data, such as the name, to `group`.
! If `obj%stressStrainModel` points to a model, it also writes that
! model to `group/stressStrainModel`.
!
! @note
! The routine does not write `obj%capillaryModel`.
! @endnote

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    !! porous material to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file to write to
    CHARACTER(*), INTENT(IN) :: group
    !! path of the HDF5 group that receives the material
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays a porous material
!
! Writes the message and the data of the material, such as its name.
! Then it writes whether `obj%stressStrainModel` points to a model.
! If it does, it displays that model.
! It does the same for `obj%capillaryModel`.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Display_test_1.F90)

INTERFACE PorousMaterialDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE PorousMaterialDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays a vector of porous materials
!
! Displays each entry `ii` of `obj` with the message `msg(ii): `.
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Display_test_2.F90)
!
! See also: [[PorousMaterial_:obj_Display]]

INTERFACE PorousMaterialDisplay
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(PorousMaterial_), INTENT(INOUT) :: obj(:)
    !! vector of porous materials to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message used as the prefix of each entry
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file; default is the screen
  END SUBROUTINE obj_Display_Vector
END INTERFACE PorousMaterialDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Displays a vector of porous material pointers
!
! Writes `msg`.
! Then, for each entry `ii`, it writes whether `obj(ii)%ptr` points to
! a material.
! If it does, it displays the material with the message `msg(ii): `.
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Display_test_2.F90)
!
! See also: [[PorousMaterial_:obj_Display]]

INTERFACE PorousMaterialDisplay
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! vector of pointers to porous materials
    CHARACTER(*), INTENT(IN) :: msg
    !! message used as the prefix of each entry
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file; default is the screen
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE PorousMaterialDisplay

!----------------------------------------------------------------------------
!                                               AddPorousMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: Adds a porous material to a vector of material pointers
!
! Creates the material named `materialName` and stores its pointer in
! `obj(materialNo)%ptr`.
! The material class comes from the material factory.
! The routine does this if `materialName` is present.
!
! If `region` and `PorousMaterialToMesh` are both present, it also sets
! `PorousMaterialToMesh(materialNo)` to `region`.
!
! @note
! The routine does not initiate the new material.
! Call `Initiate` on `obj(materialNo)%ptr` afterwards.
! @endnote
!
! @note
! `obj(materialNo)%ptr` must be null before the call.
! In a debug build, an associated pointer raises an error.
! @endnote
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/AddPorousMaterial_test_1.F90)

INTERFACE AddPorousMaterial
  MODULE SUBROUTINE obj_AddPorousMaterial( &
    obj, tMaterials, materialNo, materialName, PorousMaterialToMesh, &
    region)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! vector of material pointers
    INTEGER(I4B), INTENT(IN) :: tMaterials
    !! total number of materials; `materialNo` must not exceed it
    INTEGER(I4B), INTENT(IN) :: materialNo
    !! index of the entry of `obj` to set
    CHARACTER(*), OPTIONAL, INTENT(IN) :: materialName
    !! name of the material class to create; if absent, the routine
    !! leaves `obj` unchanged
    TYPE(MeshSelection_), OPTIONAL, INTENT(IN) :: region
    !! mesh region of the material; needs `PorousMaterialToMesh`
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: PorousMaterialToMesh(:)
    !! mesh region of each material; entry `materialNo` becomes `region`
  END SUBROUTINE obj_AddPorousMaterial
END INTERFACE AddPorousMaterial

!----------------------------------------------------------------------------
!                                        GetPorousMaterialPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-08
! summary: Returns the pointer to one porous material
!
! Returns the pointer `obj(materialNo)%ptr`.
! The result is null if that entry is not set.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/GetPorousMaterialPointer_test_1.F90)

INTERFACE GetPorousMaterialPointer
  MODULE FUNCTION obj_GetPorousMaterialPointer(obj, materialNo) RESULT(ans)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! vector of material pointers
    INTEGER(I4B), INTENT(IN) :: materialNo
    !! index of the entry; at most `SIZE(obj)`
    CLASS(PorousMaterial_), POINTER :: ans
    !! pointer to the material
  END FUNCTION obj_GetPorousMaterialPointer
END INTERFACE GetPorousMaterialPointer

!----------------------------------------------------------------------------
!                                         GetStressStrainModelPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-10
! summary: Returns the stress-strain model pointer
!
! Returns the pointer `obj%stressStrainModel`.
! The result is null if the material has no stress-strain model.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/GetStressStrainModelPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetStressStrainModelPointer(obj) RESULT(ans)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    !! porous material
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
    !! pointer to the stress-strain model
  END FUNCTION obj_GetStressStrainModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetCapillaryModelPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-10
! summary: Returns the capillary model pointer
!
! Returns the pointer `obj%capillaryModel`.
! The result is null if the material has no capillary model.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/GetCapillaryModelPointer_test_1.F90)
!
! See also: [[PorousMaterial_:obj_IsCapillaryModelAssociated]]

INTERFACE
  MODULE FUNCTION obj_GetCapillaryModelPointer(obj) RESULT(ans)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    !! porous material
    CLASS(AbstractCapillaryModel_), POINTER :: ans
    !! pointer to the capillary model
  END FUNCTION obj_GetCapillaryModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                         IsCapillaryModelAssociated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-10
! summary: Tells whether the material has a capillary model
!
! Returns `.TRUE.` if `obj%capillaryModel` points to a model.
! Otherwise it returns `.FALSE.`.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/IsCapillaryModelAssociated_test_1.F90)
!
! See also: [[PorousMaterial_:obj_GetCapillaryModelPointer]]

INTERFACE
  MODULE FUNCTION obj_IsCapillaryModelAssociated(obj) RESULT(ans)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    !! porous material
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the capillary model exists
  END FUNCTION obj_IsCapillaryModelAssociated
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads one porous material from a TOML table
!
! Deallocates `obj`, then reads the material data from `table`.
! This covers the name and the properties.
!
! Next it looks for the keys `stressStrainModel` and `capillaryModel`.
! The value of each key is the name of a model class and of a
! sub-table of `table`.
! For each key found, the routine creates a model of that class.
! It reads the model data from the sub-table and stores the model
! pointer in `obj`.
! A key that is absent leaves the model pointer null.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/ImportFromToml_test_1.F90)
!
! See also: [[PorousMaterial_:obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, region, dom)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material to read
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds the material
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: region
    !! mesh region of the material
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain to which the material belongs
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads several porous materials from a TOML table
!
! For each name in `materialNames`, it looks for a sub-table of `table`
! with that name.
! It allocates `obj(ii)%ptr` if it is null, reads the material from the
! sub-table, and sets the name of the material.
! If `region` is present, it reads the mesh region of each material too.
!
! `tsize` returns the number of names found in `table`.
! In a debug build, a missing name raises an error.
!
! @note
! `obj` and `region` must have at least `SIZE(materialNames)` entries.
! @endnote
!
! Examples
!
! - [test 3](|classes|PorousMaterial/examples/ImportFromToml_test_3.F90)
!
! See also: [[PorousMaterial_:obj_ImportFromToml1]]

INTERFACE PorousMaterialImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, table, materialNames, tsize, region, dom)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! material pointers to fill; allocate before the call
    !! with `SIZE(obj) >= SIZE(materialNames)`
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds one sub-table per material
    TYPE(String), INTENT(IN) :: materialNames(:)
    !! names of the materials to read; each is a sub-table name
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of materials found in `table`;
    !! equals `SIZE(materialNames)` if `table` has all of them
    TYPE(MeshSelectionPointer_), OPTIONAL, INTENT(INOUT) :: region(:)
    !! mesh regions to fill; allocate before the call
    !! with `SIZE(region) >= SIZE(materialNames)`
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE PorousMaterialImportFromToml

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads several porous materials from a TOML file
!
! 1. Opens the TOML file, given by `afile` or `filename`, and finds
!    the table `tomlName`.
! 2. Reads the list `porousMaterialNames` from that table.
! 3. Resizes `obj`, and `region` if present, to the number of names.
! 4. Reads each material, as [[PorousMaterial_:obj_ImportFromToml2]]
!    does.
!
! `tsize` returns the number of materials found.
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/ImportFromToml_test_2.F90)
!
! See also: [[PorousMaterial_:obj_ImportFromToml2]]

INTERFACE PorousMaterialImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml3( &
    obj, tomlName, afile, filename, printToml, tsize, region, dom)
    TYPE(PorousMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! material pointers; the routine sizes it
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the TOML table that holds the material names
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the TOML data
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the TOML file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if `.TRUE.`, prints the TOML data
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of materials found; see [[PorousMaterial_:obj_ImportFromToml2]]
    TYPE(MeshSelectionPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      region(:)
    !! mesh regions of the materials; the routine sizes it
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE PorousMaterialImportFromToml

!----------------------------------------------------------------------------
!                                             ReadPorousMaterialNamesFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary: Reads the list of porous material names from a TOML table
!
! Reads the string list with the key `porousMaterialNames` from `table`.
! The key starts with a lowercase `p`.
! The routine reallocates `materialNames` and returns its size in `tsize`.
! In a debug build, a missing key raises an error.
!
! Use it as the first step of reading several materials:
!
! 1. Call `PorousMaterialNamesFromToml` to get `materialNames` and `tsize`.
! 2. Allocate `obj(tsize)` and, if needed, `region(tsize)`.
! 3. Call `PorousMaterialImportFromToml` with `table` and `materialNames`.
!
! The table looks like this:
!
! ```toml
! porousMaterialNames = ['Porous1', 'Porous2', 'Porous3']
! # other data
! ```
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/PorousMaterialNamesFromToml_test_1.F90)
!
! See also: [[PorousMaterial_:obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE PorousMaterialNamesFromToml( &
    table, materialNames, tsize)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds the key `porousMaterialNames`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: materialNames(:)
    !! names read from the table; the routine reallocates it
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of names, that is `SIZE(materialNames)`
  END SUBROUTINE PorousMaterialNamesFromToml
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PorousMaterial_Class
