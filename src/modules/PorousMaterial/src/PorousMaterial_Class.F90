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

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This module defines a class called [[PorousMaterial_]]
!
!# PorousMaterial_Class
!
! This module defines a class called [[PorousMaterial_]], which defines a
! Porous material and its behavior. Other than defining the class,
! this module makes a routine called
! [[PorousMaterial_Class:SetPorousMaterialParam]] public.
! This routine can be used for Setting the options in [[ParameterList_]]
! object.

MODULE PorousMaterial_Class
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE MeshSelection_Class, ONLY: MeshSelectionPointer_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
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

!> authors: Vikas Sharma, Ph. D.
! date: 1 Oct 2021
! summary: porousMaterial class for material modeling of Porouss
!
!# Introduction
! porousMaterial class is a child of [[AbstractMaterial_]].
! It is used for modeling the behavior of Porouss.

TYPE, EXTENDS(AbstractMaterial_) :: PorousMaterial_
  CLASS(AbstractSolidMechanicsModel_), POINTER :: stressStrainModel => NULL()
  !! Pointer to stress strain material behavior of porous medium
  CLASS(AbstractCapillaryModel_), POINTER :: capillaryModel => NULL()
  !! pointer to capillary model
CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  FINAL :: obj_Final

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetStressStrainModelPointer => &
    obj_GetStressStrainModelPointer
  !! Get stressStrainModel pointer stored inside PorousMaterial
  PROCEDURE, PUBLIC, PASS(obj) :: GetCapillaryModelPointer => &
    obj_GetCapillaryModelPointer
  !! Get capillaryModel pointer stored inside PorousMaterial
  PROCEDURE, PUBLIC, PASS(obj) :: IsCapillaryModelAssociated => &
    obj_IsCapillaryModelAssociated
  !! Returns true if capillaryModel pointer is associated
END TYPE PorousMaterial_

!----------------------------------------------------------------------------
!                                                         TypePorousMaterial
!----------------------------------------------------------------------------

TYPE(PorousMaterial_), PARAMETER :: TypePorousMaterial = PorousMaterial_()

!----------------------------------------------------------------------------
!                                                     PorousMaterialPointer_
!----------------------------------------------------------------------------

TYPE :: PorousMaterialPointer_
  CLASS(PorousMaterial_), POINTER :: ptr => NULL()
END TYPE PorousMaterialPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: This routine initiates the instance of `PorousMaterial`
!
!# Introduction
! This routine initiates the instance of `PorousMaterial_`.
! It reads the arguments and sets the options of `PorousMaterial`
!
!- `PorousMaterial/name`
!- `PorousMaterial/stresStrainModel`
!
! This routine calls the [[MaterialFactory:PorousMechanicsModelFactory]] to
! construct the [[PorousMaterial_:stressStrainModel]].
!
! If the `PorousMaterial/stressStrainModel` is already associated, then
! the routine will produce error, so make sure the
! [[PorousMaterial_:stressStrainModel]] is nullified before calling it.
!
! This method does not initiate the stressStrainModel,
! after this method call, user should get the pointer of
! stressStrainModel and call Initiate method on it.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, name, stressStrainModel, &
                                 capillaryModel)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: name
    !! It is the name of the material
    CHARACTER(*), OPTIONAL, INTENT(IN) :: stressStrainModel
    !! Name of the child-class of `AbstractPorousMechanicsModel_`
    !! For example `LinearElasticModel`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: capillaryModel
    !! Name of the child-class of `AbstractCapillaryModel_`
    !! For example `VanGanuchetan`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                          Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine deallocates the instance
!
!# Introduction
!
! This routine deallocates the memory allocated to the instance of
! `PorousMaterial_`.
!
!@warning
! This routine also deallocates [[PorousMaterial_:stressStrainModel]], if
! it is associated.
!@endwarning
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Deallocate_test_1.F90)
! - [test 3](|classes|PorousMaterial/examples/Deallocate_test_3.F90)

INTERFACE PorousMaterialDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material; it also deallocates its models, which it owns
  END SUBROUTINE obj_Deallocate
END INTERFACE PorousMaterialDeallocate

!----------------------------------------------------------------------------
!                                                    PorousMaterialFreeModels
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-02
! summary: Deallocate the models of the material (private)
!
! Deallocates the stress strain model and the capillary model, which the
! material owns (classes#663), and nullifies the pointers.

INTERFACE
  MODULE SUBROUTINE PorousMaterialFreeModels(obj)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material
  END SUBROUTINE PorousMaterialFreeModels
END INTERFACE

!----------------------------------------------------------------------------
!                                          Final@ConstructorMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine deallocates the instance

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(PorousMaterial_), INTENT(INOUT) :: obj
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocate the vector
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Deallocate_test_2.F90)

INTERFACE PorousMaterialDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(PorousMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
  END SUBROUTINE Deallocate_Vector
END INTERFACE PorousMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocate the vector of pointer
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Deallocate_test_2.F90)

INTERFACE PorousMaterialDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(PorousMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE PorousMaterialDeallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Reallocate the vector
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Reallocate_test_1.F90)

INTERFACE PorousMaterialReallocate
  MODULE SUBROUTINE Reallocate_Vector(obj, tsize)
    TYPE(PorousMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    INTEGER(I4B), INTENT(IN) :: tsize
  END SUBROUTINE Reallocate_Vector
END INTERFACE PorousMaterialReallocate

!----------------------------------------------------------------------------
!                                              Reallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Reallocate the vector of pointer
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Reallocate_test_1.F90)

INTERFACE PorousMaterialReallocate
  MODULE SUBROUTINE Reallocate_Ptr_Vector(obj, tsize)
    TYPE(PorousMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    INTEGER(I4B), INTENT(IN) :: tsize
  END SUBROUTINE Reallocate_Ptr_Vector
END INTERFACE PorousMaterialReallocate

!----------------------------------------------------------------------------
!                                                          Import@HDFMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: Import the porous material from an HDF5 file
!
! Reads a porous material that [[PorousMaterial_:Export]] wrote under
! `group`.
!
! 1. It deallocates `obj` with its stress-strain model and its capillary
!    model.
! 2. It reads the data of `AbstractMaterial_` with
!    [[AbstractMaterialImport]]: the name and the properties.
! 3. If `group/stressStrainModel` exists, it creates the model with
!    `PoroMechanicsModelFactory` from the name in
!    `group/stressStrainModel/StringR0/className`. Then it calls its
!    `Import` with `group/stressStrainModel`.
! 4. It does the same for `group/capillaryModel` with
!    `CapillaryModelFactory`.
!
! A model that is not in the file stays null.
!
! Changes:
!   - 2026-12-21: Reads the capillary model, easifem/classes#1292. Creates
!     the stress-strain model from its class name, easifem/classes#1293.
!     It deallocates `obj` first.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Export_test_1.F90)
!
! See also: [[PorousMaterial_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    !! porous material
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! group that holds the material
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@HDFMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: Export the porous material to an HDF5 file
!
! Writes the porous material under `group`.
!
! 1. It writes the data of `AbstractMaterial_` with
!    [[AbstractMaterialExport]]: `group/name` and the properties.
! 2. If the stress-strain model is associated, it writes the name of its
!    class to `group/stressStrainModel/StringR0/className` and calls its
!    `Export` with `group/stressStrainModel`.
! 3. It does the same for the capillary model with `group/capillaryModel`.
!
! `Import` needs the class name to create the model again. The name of a
! model, which `GetName` returns, can be any text.
!
! @note
! `obj` must be initiated, and `hdf5` open with write access.
! Debug builds check this in [[AbstractMaterialExport]].
! @endnote
!
! Changes:
!   - 2026-12-21: Writes the capillary model, easifem/classes#1292, and
!     the class names of the models, easifem/classes#1293
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Export_test_1.F90)
!
! See also: [[PorousMaterial_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    !! porous material
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! group in which the material is written
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine displays the content of the instance
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/Display_test_1.F90)

INTERFACE PorousMaterialDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: msg
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
  END SUBROUTINE obj_Display
END INTERFACE PorousMaterialDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine displays the content of the instance
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Display_test_2.F90)

INTERFACE PorousMaterialDisplay
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(PorousMaterial_), INTENT(INOUT) :: obj(:)
    CHARACTER(*), INTENT(IN) :: msg
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
  END SUBROUTINE obj_Display_Vector
END INTERFACE PorousMaterialDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: This routine displays the content of the instance
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/Display_test_2.F90)

INTERFACE PorousMaterialDisplay
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    CHARACTER(*), INTENT(IN) :: msg
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE PorousMaterialDisplay

!----------------------------------------------------------------------------
!                                               AddPorousMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary:  Add a Porous material to the vector of PorousMaterialPointer_
!
!# Introduction
!
! This routine adds a Porous material to the vector of PorousMaterialPointer_.
! It uses the [[MaterialFactory:PorousMaterialFactory]] to get the
! correct PorousMaterial_ pointer and set it to
! obj(materialNo)%ptr.
! If region and PorousMaterialToMesh are provided,
! then it sets PorousMaterialToMesh(materialNo) = region.
!
! Note that this method will not initiate obj(materialNo)%ptr
! After this call user has to call Initiate method on it
!
! Without `materialName`, the routine only sets the region: it may be
! called again with `region` and `PorousMaterialToMesh` for a material
! that already exists, and it keeps that material. In a debug build,
! `obj` is checked (size, pointer not yet associated) only when
! `materialName` is present.
!
! Changes:
!   - 2026-12-20: The debug checks of `obj` run only with
!     `materialName`. Before, a call with only `region` raised an error
!     for an existing material and could index `obj` out of bounds
!     (#1295).
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/AddPorousMaterial_test_1.F90)
! - [test 2](|classes|PorousMaterial/examples/AddPorousMaterial_test_2.F90)
!   set only the region of an existing material

INTERFACE AddPorousMaterial
  MODULE SUBROUTINE obj_AddPorousMaterial( &
    obj, tMaterials, materialNo, materialName, PorousMaterialToMesh, &
    region)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! vector of porous materials
    INTEGER(I4B), INTENT(IN) :: tMaterials
    !! total number of porous materials; used only in debug checks
    INTEGER(I4B), INTENT(IN) :: materialNo
    !! index of the material in `obj` and `PorousMaterialToMesh`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: materialName
    !! Name of the material
    !! If it is provided then we call PorousMaterialFactory to
    !! get a correct PorousMaterial_ pointer and
    !! set it to obj(materialNo)%ptr
    TYPE(MeshSelection_), OPTIONAL, INTENT(IN) :: region
    !! If region is present then it is set to the PorousMaterialToMesh
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: PorousMaterialToMesh(:)
    ! If PorousMaterialToMesh is provided, then we check if region is present.
    ! If both are present, the we set
    ! PorousMaterialToMesh(materialNo) = region
  END SUBROUTINE obj_AddPorousMaterial
END INTERFACE AddPorousMaterial

!----------------------------------------------------------------------------
!                                        GetPorousMaterialPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-08
! summary:  Get a Porous material pointer
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/GetPorousMaterialPointer_test_1.F90)

INTERFACE GetPorousMaterialPointer
  MODULE FUNCTION obj_GetPorousMaterialPointer(obj, materialNo) RESULT(ans)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    INTEGER(I4B), INTENT(IN) :: materialNo
    CLASS(PorousMaterial_), POINTER :: ans
  END FUNCTION obj_GetPorousMaterialPointer
END INTERFACE GetPorousMaterialPointer

!----------------------------------------------------------------------------
!                                         GetStressStrainModelPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-02-10
! summary: Get stressStrainModel pointer
!
!# GetStressStrainModelPointer
!
! Get stressStrainModel pointer stored inside PorousMaterial.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/GetStressStrainModelPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetStressStrainModelPointer(obj) RESULT(ans)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    CLASS(AbstractSolidMechanicsModel_), POINTER :: ans
  END FUNCTION obj_GetStressStrainModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetCapillaryModelPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-10
! summary: Get capillaryModel pointer
!
!# GetCapillaryModelPointer
!
! Get capillaryModel pointer from porousMaterial.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/GetCapillaryModelPointer_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCapillaryModelPointer(obj) RESULT(ans)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    CLASS(AbstractCapillaryModel_), POINTER :: ans
  END FUNCTION obj_GetCapillaryModelPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                         IsCapillaryModelAssociated@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-10
! summary: Get status of capillaryModel pointer
!
!# IsCapillaryModelAssociated
!
! Returns true if capillaryModel pointer from porousMaterial.
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/IsCapillaryModelAssociated_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsCapillaryModelAssociated(obj) RESULT(ans)
    CLASS(PorousMaterial_), INTENT(IN) :: obj
    LOGICAL(LGT) :: ans
  END FUNCTION obj_IsCapillaryModelAssociated
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate PorousMaterial_ from the toml table
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/ImportFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, region, dom)
    CLASS(PorousMaterial_), INTENT(INOUT) :: obj
    TYPE(toml_table), INTENT(INOUT) :: table
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: region
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate param from the toml table
!
!# Introduction
!
!  This routine initiates several PorousMaterialPointer_ objects
!  from the array of toml table
!
! For each name in `materialNames` it reads the sub-table of that name.
! A name without its sub-table is a user error: a debug build raises an
! error and returns, with `tsize` the number of materials read before
! it. A release build does not check it.
!
! Changes:
!   - 2026-12-20: A missing sub-table is an error; `tsize` counts the
!     materials read. Before, the routine passed the missing table to
!     `ImportFromToml` and crashed (#1294).
!
! Examples
!
! - [test 3](|classes|PorousMaterial/examples/ImportFromToml_test_3.F90)
! - [test 4](|classes|PorousMaterial/examples/ImportFromToml_test_4.F90)
!   a name without its sub-table

INTERFACE PorousMaterialImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, table, materialNames, tsize, region, dom)
    TYPE(PorousMaterialPointer_), INTENT(INOUT) :: obj(:)
    !! Should be allocated outside
    !! The size should be atleast size of materialNames
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table to returned
    TYPE(String), INTENT(IN) :: materialNames(:)
    !! Material names that will be read from the toml table
    !! It should be provided by the user
    !! In the table we will look for nodes with these names
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of materials read; SIZE(materialNames) when all are found
    TYPE(MeshSelectionPointer_), OPTIONAL, INTENT(INOUT) :: region(:)
    !! It should be allocated outside
    !! The size of regions should be alteast size of materialNames
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! Domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE PorousMaterialImportFromToml

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate kernel from the toml file
!
! Examples
!
! - [test 2](|classes|PorousMaterial/examples/ImportFromToml_test_2.F90)

INTERFACE PorousMaterialImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml3( &
    obj, tomlName, afile, filename, printToml, tsize, region, dom)
    TYPE(PorousMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    CHARACTER(*), INTENT(IN) :: tomlName
    !! tomlName
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Text file to read the toml file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! See docs of `obj_ImportFromToml2`
    TYPE(MeshSelectionPointer_), OPTIONAL, ALLOCATABLE, INTENT(INOUT) :: &
      region(:)
    !! It should be allocated outside
    !! The size of region should be alteast size of materialNames
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! Domain to which the materials belong
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE PorousMaterialImportFromToml

!----------------------------------------------------------------------------
!                                                PorousMaterialNamesFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-30
! summary:  Read porousMaterialNames from the toml table
!
!# Introduction
!
! This routine reads the names of the porous materials, the string
! array `porousMaterialNames`, from the toml table. It reallocates
! `materialNames` and returns its size in `tsize`.
!
! Then you can allocate a vector of PorousMaterialPointer_ with tsize
! and call PorousMaterialImportFromToml to read the materials.
!
! The table looks like the table `[kernel]` of
! `PorousMaterial/examples/PorousMaterial.toml`:
!
! ```toml
! [kernel]
! porousMaterialNames = ["sand", "clay"]
! # one sub-table per name: [kernel.sand] and [kernel.clay]
! ```
!
! To read the materials:
!
! 1. CALL PorousMaterialNamesFromToml(table, materialNames, tsize)
! 2. ALLOCATE(obj(tsize), region(tsize))
! 3. CALL PorousMaterialImportFromToml(obj, table, materialNames, tsize, &
!                                     region, dom)
!
! Examples
!
! - [test 1](|classes|PorousMaterial/examples/PorousMaterialNamesFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE PorousMaterialNamesFromToml( &
    table, materialNames, tsize)
    TYPE(toml_table), INTENT(INOUT) :: table
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: materialNames(:)
    !! materialNames to be read from the toml table
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Size of the materialNames
  END SUBROUTINE PorousMaterialNamesFromToml
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PorousMaterial_Class
