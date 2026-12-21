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

!> authors: Vikas Sharma, Ph. D.
! date: 27 Aug 2021
! summary: Abstract class for Material behavior

MODULE AbstractMaterial_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HashTables, ONLY: HashTable_
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
USE UserFunction_Class, ONLY: UserFunction_
USE UserFunction_Class, ONLY: UserFunctionPointer_
IMPLICIT NONE

PRIVATE
PUBLIC :: AbstractMaterial_
PUBLIC :: AbstractMaterialPointer_
PUBLIC :: AbstractMaterialInitiate
PUBLIC :: AbstractMaterialDeallocate
PUBLIC :: AbstractMaterialImport
PUBLIC :: AbstractMaterialExport
PUBLIC :: AbstractMaterialDisplay
PUBLIC :: AbstractMaterialImportFromToml
PUBLIC :: TypeMaterial

REAL(DFP), PARAMETER :: expandScale1 = math%two
!! growth factor of the property storage when its size is at most
!! `thresholdSize`
REAL(DFP), PARAMETER :: expandScale2 = 1.2_DFP
!! growth factor of the property storage when its size is above
!! `thresholdSize`
INTEGER(I4B), PARAMETER :: thresholdSize = 20
!! size of the first property storage and the switch between the two
!! growth factors
!! name of the `property` key in the toml table `tomlName`.
!! It is a table or a table of tables with the file name, see
!! `ImportFromToml`.

!----------------------------------------------------------------------------
!                                                              TypeMaterial_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Names of the material types
!
! Holds the strings that name the type of a material.
! Use the parameter `TypeMaterial` to read them, for example
! `TypeMaterial%solid`.

TYPE :: TypeMaterial_
  CHARACTER(5) :: solid = "SOLID"
  !! name of a solid material
  CHARACTER(5) :: fluid = "FLUID"
  !! name of a fluid material
END TYPE TypeMaterial_

TYPE(TypeMaterial_), PARAMETER :: TypeMaterial = TypeMaterial_()
!! constant of `TypeMaterial_` with the default names

!----------------------------------------------------------------------------
!                                                          AbstractMaterial_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-02
! summary: Abstract Material class
!
! Base class for materials. A material has a name and a set of named
! properties. Each property is a `UserFunction_`, so it can be a
! constant or a function of space, time or both.
!
! The class keeps a hash table that maps a property name to its index
! in the property array. Child classes add the physics of a material.
!
! Use `ImportFromToml` to read a material from a toml file.

TYPE, ABSTRACT :: AbstractMaterial_
  PRIVATE
  LOGICAL(LGT) :: isInit = math%no
  !! `.TRUE.` after Initiate or ImportFromToml
  INTEGER(I4B) :: tProperties = math%zero_i
  !! Total number of properties
  TYPE(String) :: name
  !! name of the material
  TYPE(HashTable_) :: tbl
  !! Hash table for name to index mapping
  TYPE(UserFunctionPointer_), ALLOCATABLE :: matProps(:)
  !! material properties
CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data and reset the material

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the material

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export the material and its properties to an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import the material and its properties from an HDF5 file

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import the material from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import the material from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Generic name for the two toml imports

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaterialPointer => &
    obj_GetMaterialPointer
  !! Get a pointer to a property
  PROCEDURE, PUBLIC, PASS(obj) :: IsMaterialPresent => obj_IsMaterialPresent
  !! Check if a property is present
  PROCEDURE, PUBLIC, PASS(obj) :: HasPropArgType => obj_HasPropArgType
  !! Is the function of one of the properties of this kind of argument
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  !! Get the name of the material

  ! @SetMethods
  PROCEDURE, PASS(obj) :: AddMaterial1 => obj_AddMaterial1
  !! Add one property by name
  PROCEDURE, PASS(obj) :: AddMaterial2 => obj_AddMaterial2
  !! Add several properties by name
  GENERIC, PUBLIC :: AddMaterial => AddMaterial1, AddMaterial2
  !! Generic name for adding properties
  PROCEDURE, PUBLIC, PASS(obj) :: ExpandMatProps => obj_ExpandMatProps
  !! Make room for more properties
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  !! Set the name of the material
END TYPE AbstractMaterial_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to an AbstractMaterial_ object
!
! Wraps a pointer to a material, so you can build arrays of material
! pointers.
! The pointer is null at the start.

TYPE :: AbstractMaterialPointer_
  CLASS(AbstractMaterial_), POINTER :: ptr => NULL()
  !! pointer to the material, null by default
END TYPE AbstractMaterialPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Initiate the material
!
! Marks the material as initiated and sets its name.
!
! This routine does not deallocate `obj` first. A child class can set
! its own data before it calls `Initiate`.
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/Initiate_test_1.F90)

INTERFACE AbstractMaterialInitiate
  MODULE SUBROUTINE obj_Initiate(obj, name)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the material
  END SUBROUTINE obj_Initiate
END INTERFACE AbstractMaterialInitiate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Deallocate data
!
! Releases all data of the material and resets it.
! The material is no longer initiated, its name is empty, and it holds
! no properties.
!
! The material owns its properties (AddMaterial allocates them), so
! each `UserFunction_` is deallocated. A pointer from
! [[AbstractMaterial_:GetMaterialPointer]] is no longer valid afterwards.
!
! Changes:
!   - 2026-12-18: Frees the properties; before, they leaked (#1265).
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/Deallocate_test_1.F90)
! - [test 3](|classes|AbstractMaterial/examples/Deallocate_test_3.F90)
!   add and deallocate many properties, run with valgrind for leaks
!
! See also: [[obj_Deallocate_Vector]], [[obj_Deallocate_Ptr_Vector]]

INTERFACE AbstractMaterialDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
  END SUBROUTINE obj_Deallocate
END INTERFACE AbstractMaterialDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary:  Deallocate vector of AbstractMaterial_
!
! Deallocates each material in the vector, then the vector itself.
! Does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 2](|classes|AbstractMaterial/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE AbstractMaterialDeallocate
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    CLASS(AbstractMaterial_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! allocatable vector of materials
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE AbstractMaterialDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary:  Deallocate vector of AbstractMaterialPointer_
!
! Deallocates the material behind each associated pointer, nullifies
! the pointer, and then deallocates the vector.
! Does nothing if `obj` is not allocated.
!
! Examples
!
! - [test 2](|classes|AbstractMaterial/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE AbstractMaterialDeallocate
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(AbstractMaterialPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! allocatable vector of material pointers
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE AbstractMaterialDeallocate

!----------------------------------------------------------------------------
!                                                     AddMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary:  Add a material property by name
!
! Registers a property called `name`. It also creates an empty
! `UserFunction_` for the property.
! Use [[AbstractMaterial_:GetMaterialPointer]] to reach it.
!
! The storage for properties grows when it is full.
!
! @note
! The name must not be present already. Initiate the material first.
! Debug builds check both rules.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/AddMaterial_test_1.F90)
!
! See also: [[obj_AddMaterial2]], [[obj_ExpandMatProps]]

INTERFACE
  MODULE SUBROUTINE obj_AddMaterial1(obj, name)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the new property
  END SUBROUTINE obj_AddMaterial1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     AddMaterial@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary:  Add several material properties by name
!
! Adds each name in `name`, in order, as a new property.
! Every name follows the rules of [[obj_AddMaterial1]].
!
! Examples
!
! - [test 2](|classes|AbstractMaterial/examples/AddMaterial_test_2.F90)
!
! See also: [[obj_AddMaterial1]]

INTERFACE
  MODULE SUBROUTINE obj_AddMaterial2(obj, name)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    TYPE(String), INTENT(IN) :: name(:)
    !! names of the new properties
  END SUBROUTINE obj_AddMaterial2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ExpandMatProps@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Expand material properties
!
! Makes room for more properties in `obj`.
!
! 1. If no storage exists, it allocates room for 20 properties.
! 2. If the size is 20 or less, it doubles the size.
! 3. Otherwise, it grows the size by a factor of 1.2.
!
! The existing properties stay.
! [[obj_AddMaterial1]] calls this routine when the storage is full.
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/ExpandMatProps_test_1.F90)
!
! See also: [[obj_AddMaterial1]]

INTERFACE
  MODULE SUBROUTINE obj_ExpandMatProps(obj)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
  END SUBROUTINE obj_ExpandMatProps
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-14
! summary:  Set the name of the material
!
! Sets the name of the material to `name`.
! It changes nothing else.
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/SetName_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, name)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    CHARACTER(*), INTENT(IN) :: name
    !! new name of the material
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetName@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-04
! summary: Get the name of the material
!
! Returns the name given by `SetName`, `Initiate` or the key `name` of the
! toml table; an empty string if the material has no name.
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(AbstractMaterial_), INTENT(IN) :: obj
    !! abstract material
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the material
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                               IsMaterialPresent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary:  Is material present
!
! Checks whether the material has a property called `name`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the property is present
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/IsMaterialPresent_test_1.F90)
!
! See also: [[obj_AddMaterial1]]

INTERFACE
  MODULE FUNCTION obj_IsMaterialPresent(obj, name) RESULT(ans)
    CLASS(AbstractMaterial_), INTENT(IN) :: obj
    !! material object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the property
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the property is present
  END FUNCTION obj_IsMaterialPresent
END INTERFACE

!----------------------------------------------------------------------------
!                                                  HasPropArgType@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-21
! summary: Is the function of one of the properties of this kind of
!   argument
!
! Returns true if the function of at least one property in `propNames`
! has the argument type `argType`. For example, with `argType` Space the
! result says whether one of the properties is a function of space.
!
! @note
! Every name in `propNames` must be a property of the material. A debug
! build reports an error when one is not.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/HasPropArgType_test_1.F90)
!
! See also: [[obj_GetMaterialPointer]], [[obj_IsMaterialPresent]]

INTERFACE
  MODULE FUNCTION obj_HasPropArgType(obj, propNames, argType) RESULT(ans)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    TYPE(String), INTENT(IN) :: propNames(:)
    !! names of the properties
    INTEGER(I4B), INTENT(IN) :: argType
    !! argument type: Constant, Space, Time or SpaceTime
    LOGICAL(LGT) :: ans
    !! true if one of the functions has this argument type
  END FUNCTION obj_HasPropArgType
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetMaterial@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-22
! summary:  Get material
!
! Returns a pointer to the `UserFunction_` of the property `name`.
! The pointer targets the stored property, not a copy.
!
! @note
! The property must exist. Add it first with [[obj_AddMaterial1]].
! Debug builds check for a missing name.
! @endnote
!
! Returns:
!   `matPtr` : `TYPE(UserFunction_), POINTER` - the property function
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/GetMaterialPointer_test_1.F90)
!
! See also: [[obj_IsMaterialPresent]]

INTERFACE
  MODULE FUNCTION obj_GetMaterialPointer(obj, name) RESULT(matPtr)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the property
    TYPE(UserFunction_), POINTER :: matPtr
    !! pointer to the property function
  END FUNCTION obj_GetMaterialPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Import material from HDF5 file
!
! Reads a material that [[obj_Export]] wrote under `group`:
!
! 1. the name of the material from `group/name`,
! 2. the property names from `group/StringR1/propNames`, if present,
! 3. each property from `group/UserFunctionR0/<property name>` with
!    `UserFunction_%Import`.
!
! It adds each property with `AddMaterial`, so the hash table and
! `matProps` are restored. Without `propNames` the material has no
! properties. The material is initiated afterwards.
!
! @note
! Call `DEALLOCATE` on an initiated `obj` first.
! Debug builds check this.
! @endnote
!
! Changes:
!   - 2026-12-18: Imports the property names and the properties; no
!     longer work in progress (#1266).
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/Import_test_1.F90)
!   export and import a material with and without properties
!
! See also: [[obj_Export]]

INTERFACE AbstractMaterialImport
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with read access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the HDF5 group
  END SUBROUTINE obj_Import
END INTERFACE AbstractMaterialImport

!----------------------------------------------------------------------------
!                                                          Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Export material to HDF5 file
!
! Writes the material under `group`:
!
! 1. the name of the material to `group/name`,
! 2. the property names to `group/StringR1/propNames`,
! 3. each property to `group/UserFunctionR0/<property name>` with
!    `UserFunction_%Export`.
!
! A material without properties writes only its name.
! `UserFunction_%Export` handles only constant functions without an
! external callback. Debug builds check this.
!
! Changes:
!   - 2026-12-18: Exports the property names and the properties; no
!     longer work in progress (#1266).
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/Import_test_1.F90)
!   export and import a material with and without properties
!
! See also: [[obj_Import]]

INTERFACE AbstractMaterialExport
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractMaterial_), INTENT(IN) :: obj
    !! material object
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! open HDF5 file with write access
    CHARACTER(*), INTENT(IN) :: group
    !! path of the HDF5 group
  END SUBROUTINE obj_Export
END INTERFACE AbstractMaterialExport

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Display material information
!
! Prints `msg` and the `isInitiated` flag.
! If the flag is false, it prints nothing else.
!
! Otherwise it also prints:
!
! 1. the name of the material,
! 2. the number of properties,
! 3. the name and index of each property,
! 4. each property function.
!
! Changes:
!   - 2026-12-18: Raises `[END]` also when it returns early (#1267).
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/Display_test_1.F90)
! - [test 2](|classes|AbstractMaterial/examples/Display_test_2.F90)
!   `[START]` and `[END]` for a material that is not initiated

INTERFACE AbstractMaterialDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE AbstractMaterialDisplay

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate AbstractMaterial_ from a toml table
!
! Reads the name and the properties of the material from `table`.
! It marks the material as initiated.
!
! The routine first calls `obj%DEALLOCATE`, which removes the earlier
! properties.
!
! The table holds these keys:
!
! 1. `name`: the name of the material.
! 2. `propNames`: the list of property names.
! 3. One sub-table for each entry of `propNames`.
!    `UserFunction_%ImportFromToml` reads it. Its `name` key, if
!    present, gives the stored property name. Otherwise the entry of
!    `propNames` gives it.
! 4. `region`: a sub-table for the mesh selection. The routine reads it
!    when the argument `region` is present.
!
! If `region` is present, pass `dom` too. The routine passes the
! `region` sub-table and `dom` to `MeshSelection_%ImportFromToml`.
!
! Examples
!
! - [test 2](|classes|AbstractMaterial/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE AbstractMaterialImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, region, dom)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the material
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: region
    !! mesh selection to read from the `region` sub-table
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain used to read `region`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE AbstractMaterialImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate AbstractMaterial_ from a toml file
!
! Parses a toml file and reads the table `tomlName` from it.
! Then it reads the material from that table.
!
! Pass the file as an open `afile` or by its `filename`.
! Pass at least one of them.
!
! The table has the keys described in [[obj_ImportFromToml1]].
! It removes the earlier properties of `obj`.
!
! If `printToml` is true, the routine prints the table it reads.
!
! Changes:
!   - 2026-12-18: `printToml` prints the table (#1268).
!
! Examples
!
! - [test 1](|classes|AbstractMaterial/examples/ImportFromToml_test_1.F90)
!   (Test 4: `printToml`)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE AbstractMaterialImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml, region, dom)
    CLASS(AbstractMaterial_), INTENT(INOUT) :: obj
    !! material object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the material
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! open toml file with read access
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table; default false
    TYPE(MeshSelection_), OPTIONAL, INTENT(INOUT) :: region
    !! mesh selection to read from the `region` sub-table
    CLASS(AbstractDomain_), OPTIONAL, INTENT(IN) :: dom
    !! domain used to read `region`
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE AbstractMaterialImportFromToml

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractMaterial_Class
