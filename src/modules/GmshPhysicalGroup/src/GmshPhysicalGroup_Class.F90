! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

MODULE GmshPhysicalGroup_Class
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Gmsh_Class, ONLY: Gmsh_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: GmshPhysicalGroup_
PUBLIC :: GmshPhysicalGroupPointer_
PUBLIC :: GmshPhysicalGroupImportFromToml

!----------------------------------------------------------------------------
!                                                         GmshPhysicalGroup_
!----------------------------------------------------------------------------

TYPE :: GmshPhysicalGroup_
  PRIVATE
  INTEGER(I4B) :: dim = math%zero_i
  !! dimension of physical groups
  INTEGER(I4B) :: indx = math%zero_i
  !! physical id of physical group
  TYPE(String) :: name
  !! name of physical groups
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  !! ids of geometric entities

CONTAINS

  ! @Methods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: SetDim => obj_SetDim
  PROCEDURE, PUBLIC, PASS(obj) :: SetIndx => obj_SetIndx
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  PROCEDURE, PUBLIC, PASS(obj) :: SetTags => obj_SetTags
  PROCEDURE, PUBLIC, PASS(obj) :: GetDim => obj_GetDim
  PROCEDURE, PUBLIC, PASS(obj) :: GetIndx => obj_GetIndx
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  PROCEDURE, PUBLIC, PASS(obj) :: GetTags => obj_GetTags
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy

  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2

  !@GmshMethods
  PROCEDURE, PUBLIC, PASS(obj) :: CreateGmshModel => obj_CreateGmshModel
END TYPE GmshPhysicalGroup_

!----------------------------------------------------------------------------
!                                                   GmshPhysicalGroupPointer_
!----------------------------------------------------------------------------

TYPE :: GmshPhysicalGroupPointer_
  CLASS(GmshPhysicalGroup_), POINTER :: ptr => NULL()
END TYPE GmshPhysicalGroupPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Initiate a physical group
!
! Sets the dimension, the name and the index of the physical group.
! Copies the entity tags into the object.
! The new tags replace any tags stored before.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/Initiate_test_1.F90)
!
! See also: [[obj_SetTags]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, dim, tags, name, indx)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the physical group
    INTEGER(I4B), INTENT(IN) :: tags(:)
    !! ids of the geometric entities in the group
    CHARACTER(*), INTENT(IN) :: name
    !! name of the physical group
    INTEGER(I4B), INTENT(IN) :: indx
    !! physical id of the group
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetDim@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the dimension of a physical group
!
! Sets the dimension of the physical group.
! The other components stay unchanged.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetDim_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetDim(obj, dim)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the physical group
  END SUBROUTINE obj_SetDim
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the physical id of a physical group
!
! Sets the physical id `indx` of the physical group.
! The other components stay unchanged.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetIndx_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetIndx(obj, indx)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: indx
    !! physical id of the group
  END SUBROUTINE obj_SetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the name of a physical group
!
! Sets the name of the physical group.
! The other components stay unchanged.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetName_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, name)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: name
    !! name of the physical group
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetTags@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Set the entity tags of a physical group
!
! Sets the ids of the geometric entities in the physical group.
! Copies `tags` and replaces any tags stored before.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetTags_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetTags(obj, tags)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: tags(:)
    !! ids of the geometric entities in the group
  END SUBROUTINE obj_SetTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetDim@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the dimension of a physical group
!
! Returns the dimension of the physical group.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetDim_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetDim(obj) RESULT(ans)
    CLASS(GmshPhysicalGroup_), INTENT(IN) :: obj
    INTEGER(I4B) :: ans
    !! dimension of the physical group
  END FUNCTION obj_GetDim
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetIndx@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the physical id of a physical group
!
! Returns the physical id `indx` of the physical group.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetIndx_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetIndx(obj) RESULT(ans)
    CLASS(GmshPhysicalGroup_), INTENT(IN) :: obj
    INTEGER(I4B) :: ans
    !! physical id of the group
  END FUNCTION obj_GetIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the name of a physical group
!
! Returns the name of the physical group.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(GmshPhysicalGroup_), INTENT(IN) :: obj
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the physical group
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetTags@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Get the entity tags of a physical group
!
! Returns the ids of the geometric entities in the physical group.
! The result is empty if the group has no tags.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/SetTags_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetTags(obj) RESULT(ans)
    CLASS(GmshPhysicalGroup_), INTENT(IN) :: obj
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! ids of the geometric entities in the group
  END FUNCTION obj_GetTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Copy@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Copy a physical group
!
! Copies the dimension, index, name and tags of `obj2` into `obj`.
! The new tags replace any tags in `obj`.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/Copy_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    !! the copy
    CLASS(GmshPhysicalGroup_), INTENT(IN) :: obj2
    !! the physical group to copy
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Display GmshPhysicalGroup
!
! Prints the message `msg`, then the id, name and dimension of the
! physical group, whether the tags are allocated, and the tags if they
! are.
!
! Changes:
!   - 2026-12-22: prints whether the tags are allocated. Before, a group
!     without tags passed an unallocated array to `Display` (#1013).
!   - 2026-12-22: `obj` is INTENT(IN). Before, it was INTENT(INOUT),
!     although the method only reads it (#1013).
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/Display_test_1.F90)
! - [test 2](|classes|GmshPhysicalGroup/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(GmshPhysicalGroup_), INTENT(IN) :: obj
    !! the physical group to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the group
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; the default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import from toml table.
!
! Reads a physical group from a toml table.
! It then initiates `obj` with the values read.
!
! The table can hold these keys.
!
! - `dim`: dimension of the group. Required: a debug build stops with
!   an error if it is missing.
! - `id`: physical id of the group. The default is 0, so that
!   [[obj_CreateGmshModel]] lets Gmsh pick the tag.
! - `name`: name of the group. The default is
!   `physicalEntities_dim_<dim>_indx_<id>`.
! - `tags`: array of entity ids in the group. Required, as `dim`.
!
! Changes:
!   - 2026-12-22: a missing `id` gives 0. Before, a debug build stopped
!     with "id not found.", so an automatic tag needed `id = 0` (#1014).
!
! Examples
!
! - [test 2](|classes|GmshPhysicalGroup/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|GmshPhysicalGroup/examples/ImportFromToml_test_3.F90)
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    !! the physical group to fill
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the keys of one group
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-24
! summary: Import GmshPhysicalGroup from toml file
!
! Reads a physical group from a toml file.
! The group is the table named `tomlName` in the file.
! Pass the file as `afile` or by its name in `filename`.
! The table has the same keys as in [[obj_ImportFromToml1]].
! If `printToml` is true, the routine prints the table to the screen
! before it reads the group.
!
! Changes:
!   - 2026-12-22: `printToml` prints the table. Before, the routine
!     ignored it (#1015).
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/ImportFromToml_test_1.F90)
! - [test 4](|classes|GmshPhysicalGroup/examples/ImportFromToml_test_4.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    !! GmshPhysicalGroup
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the key
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! txt file that holds the toml config
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; the routine opens it,
    !! reads the toml config and closes it
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the table to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Initiate a vector of GmshPhysicalGroup_ from the toml table
!
! Reads the array of tables under the key `tomlName` in `table`.
! Each item of the array describes one physical group.
! The generic name is `GmshPhysicalGroupImportFromToml`.
!
! 1. If the key is missing, an `obj` that is not allocated gets size
!    zero, and an allocated `obj` does not change.
! 2. If `obj` is not allocated, the routine allocates it with one item
!    per table.
! 3. Each pointer of `obj` that is not associated gets a new
!    `GmshPhysicalGroup_`.
! 4. [[GmshPhysicalGroup_:ImportFromToml]] reads each group.
!
! @note
! If `obj` is already allocated, its size must equal the number of
! tables in the array.
! @endnote
!
! Changes:
!   - 2026-12-20: a missing array leaves an allocated `obj` unchanged.
!     Before, `obj` was allocated again, a runtime error (#959).
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/GmshPhysicalGroupImportFromToml_test_1.F90)
!
! See also: [[obj_ImportFromToml4]]

INTERFACE GmshPhysicalGroupImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml3(obj, table, tomlName)
    TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the physical groups read from the table
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the key `tomlName`
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the key that holds the array of groups
  END SUBROUTINE obj_ImportFromToml3
END INTERFACE GmshPhysicalGroupImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-25
! summary: Import a vector of GmshPhysicalGroupPointer_ from toml file
!
! Reads the toml config from a file and fills `obj` with the physical
! groups found under the key `tomlName`.
! Pass the file as `afile` or by its name in `filename`.
! The generic name is `GmshPhysicalGroupImportFromToml`.
!
! Each item of the array holds one group in the format described in
! [[GmshPhysicalGroup_:ImportFromToml]].
! See [[obj_ImportFromToml3]] for the rules on `obj`.
! If `printToml` is true and the array is in the file, the routine
! prints each table of the array to the screen before it reads the
! groups.
!
! Changes:
!   - 2026-12-22: `printToml` prints the array. Before, the routine
!     ignored it (#964, #1015).
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/GmshPhysicalGroupImportFromToml_test_1.F90)
! - [test 2](|classes|GmshPhysicalGroup/examples/GmshPhysicalGroupImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml3]]

INTERFACE GmshPhysicalGroupImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml4( &
    obj, tomlName, afile, filename, printToml)
    TYPE(GmshPhysicalGroupPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the physical groups read from the toml config
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the key that holds the array of groups
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! txt file that holds the toml config
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file; the routine opens it,
    !! reads the toml config and closes it
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print each table of the array to the screen.
    !! Default: false
  END SUBROUTINE obj_ImportFromToml4
END INTERFACE GmshPhysicalGroupImportFromToml

!----------------------------------------------------------------------------
!                                                 CreateGmshModel@GmshMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-26
! summary: Create gmsh model for GmshPhysicalGroup_
!
! Adds the physical group `obj` to the model of `gmsh`.
! The group uses its dimension, entity tags and name.
!
! If `obj%indx` is not zero, the group gets that id.
! If `obj%indx` is zero, Gmsh picks the id and the routine stores it
! in `obj%indx`.
!
! The routine does nothing if the tags of `obj` are not allocated.
!
! Examples
!
! - [test 1](|classes|GmshPhysicalGroup/examples/CreateGmshModel_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_CreateGmshModel(obj, gmsh)
    CLASS(GmshPhysicalGroup_), INTENT(INOUT) :: obj
    !! the physical group to add
    TYPE(Gmsh_), INTENT(INOUT) :: gmsh
    !! the Gmsh session that holds the model
  END SUBROUTINE obj_CreateGmshModel
END INTERFACE

END MODULE GmshPhysicalGroup_Class
