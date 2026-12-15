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

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Data type for the physical groups of a gmsh mesh file

MODULE mshPhysicalNames_Class
USE BaseType
USE String_Class
USE GlobalData
USE TxtFile_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE
INTEGER(I4B), PARAMETER :: maxStrLen = 1024

!----------------------------------------------------------------------------
!                                                          mshPhysicalNames_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Physical groups of a gmsh mesh file
!
! A physical group has a spatial dimension, a tag and a name.
! Gmsh writes them in the `$PhysicalNames` section of a `.msh` file.
! Each component below is an array with one entry per group.
! The entry at index `k` of every array belongs to the same group.
!
! Use `Read` to fill the object from a mesh file. Use `Write` to write it
! back. The component `isInitiated` is `.TRUE.` after a successful read.

TYPE :: mshPhysicalNames_
  PRIVATE
  LOGICAL(LGT), PUBLIC :: isInitiated = .FALSE.
    !! True after `mshPhysicalNames_` has data.
  INTEGER(I4B), ALLOCATABLE :: NSD(:)
    !! spatial dimension of each physical group
  INTEGER(I4B), ALLOCATABLE :: tag(:)
    !! Unique ID of each physical group
  INTEGER(I4B), ALLOCATABLE :: numElements(:)
    !! Number of elements in each physical group
  INTEGER(I4B), ALLOCATABLE :: numNodes(:)
    !! Number of nodes in each physical nodes
  TYPE(IntVector_), ALLOCATABLE :: entities(:)
    !! Tags of Entities in each physical group
  TYPE(String), ALLOCATABLE :: physicalName(:)
    !! Physical name of each physical group
CONTAINS
  PRIVATE
  FINAL :: pn_final
  !! Finalizer
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => pn_Deallocate
  !! To deallocate data
  PROCEDURE, PUBLIC, PASS(obj) :: GotoTag => pn_GotoTag
  !! Search tag for physical group in mesh file
  PROCEDURE, PUBLIC, PASS(obj) :: READ => pn_Read
  !! Read contents from mesh file
  PROCEDURE, PUBLIC, PASS(obj) :: WRITE => pn_Write
  !! Write contents to a mesh file
  PROCEDURE, PUBLIC, PASS(Obj) :: Display => pn_Display
  !! Displays the content
  PROCEDURE, PUBLIC, PASS(obj) :: getTotalPhysicalEntities => &
    & pn_getTotalPhysicalEntities
  !! Returns total number of physical entities, points, surface, volumes
  GENERIC, PUBLIC :: getIndex => pn_getIndex_a, pn_getIndex_b, &
    & pn_getIndex_c, pn_getIndex_d, pn_getIndex_e
  PROCEDURE, PASS(obj) :: pn_getIndex_a
  !! Returns the index of a physical group
  PROCEDURE, PASS(obj) :: pn_getIndex_b
  !! Returns the index of a physical group
  PROCEDURE, PASS(obj) :: pn_getIndex_c
  !! Returns the index of a physical group
  PROCEDURE, PASS(obj) :: pn_getIndex_d
  !! Returns the index of a physical group
  PROCEDURE, PASS(Obj) :: pn_getIndex_e
  PROCEDURE, PUBLIC, PASS(Obj) :: getPhysicalNames => pn_getPhysicalNames
  !! Returns the physical names
  PROCEDURE, PUBLIC, PASS(Obj) :: getPhysicalTags => pn_getPhysicalTags
  !! Returns tags of physical entities
  PROCEDURE, PUBLIC, PASS(obj) :: WhoAmI => pn_WhoAmI
  !! Enquire about "volume, surface, curve, point'
  PROCEDURE, PUBLIC, PASS(obj) :: OutputFileName => pn_OutputFileName
  !! Returns output files
  PROCEDURE, PUBLIC, PASS(Obj) :: AppendEntities => pn_AppendEntities
  !! Append entries to entities
  PROCEDURE, PUBLIC, PASS(Obj) :: IncNumElements => pn_IncNumElements
  PROCEDURE, PUBLIC, PASS(Obj) :: IncNumNodes => pn_IncNumNodes
  PROCEDURE, PUBLIC, PASS(Obj) :: getEntities => pn_getEntities
  PROCEDURE, PUBLIC, PASS(Obj) :: getNSD => pn_getNSD
  PROCEDURE, PUBLIC, PASS(Obj) :: getNumElements => pn_getNumElements
  PROCEDURE, PUBLIC, PASS(Obj) :: getNumNodes => pn_getNumNodes
  PROCEDURE, PUBLIC, PASS(Obj) :: setNumNodes => pn_setNumNodes
END TYPE mshPhysicalNames_

PUBLIC :: mshPhysicalNames_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE(mshPhysicalNames_), PARAMETER, PUBLIC :: &
  & TypeMSHPhysicalNames = &
  & mshPhysicalNames_( &
  & NSD=NULL(), &
  & Tag=NULL(), &
  & numElements=NULL(), &
  & numNodes=NULL(), &
  & PhysicalName=NULL(), &
  & Entities=NULL())

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: mshPhysicalNamesPointer_
  CLASS(mshPhysicalNames_), POINTER :: ptr => NULL()
END TYPE mshPhysicalNamesPointer_

PUBLIC :: mshPhysicalNamesPointer_

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[mshPhysicalNames_]]
!
! The compiler calls this routine when it destroys an object.
! It frees all components of `obj`.
!
! See also: [[mshPhysicalNames_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE pn_final(obj)
    TYPE(mshPhysicalNames_), INTENT(INOUT) :: obj
    !! the object to destroy
  END SUBROUTINE pn_final
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Frees the data of [[mshPhysicalNames_]]
!
! The routine deallocates all components and sets `obj%isInitiated` to
! `.FALSE.`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesDeallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE pn_Deallocate(obj)
    CLASS(mshPhysicalNames_), INTENT(INOUT) :: obj
    !! the physical names to empty
  END SUBROUTINE pn_Deallocate
END INTERFACE

INTERFACE DEALLOCATE
  MODULE PROCEDURE pn_Deallocate
END INTERFACE DEALLOCATE

PUBLIC :: DEALLOCATE

!----------------------------------------------------------------------------
!                                                                    GotoTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Moves a mesh file to the `$PhysicalNames` line
!
! The routine searches the file for the line `$PhysicalNames`.
! On success, the next read on `mshFile` gets the line after it.
! On other systems the search starts at the top of the file.
! On `macOS` it starts at the current position. At the end of the file
! it closes and opens the file again, and goes on from the top.
!
! If the file is not open for reading, debug builds also raise an error
! through the exception handler.
!
! @note
! The file must be open with read access.
! @endnote
!
! Changes:
!   - 2026-12-15: Release builds return `error` and raise no error
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesGotoTag_test_1.F90)
!
! See also: [[mshPhysicalNames_:Read]]

INTERFACE
  MODULE SUBROUTINE pn_GotoTag(obj, mshFile, error)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names; not changed
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the mesh file, open for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, -1 if the file is not open for reading,
    !! -2 if the line is not found
  END SUBROUTINE pn_GotoTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Reads the `$PhysicalNames` section of a mesh file
!
! 1. It searches the file for the `$PhysicalNames` line.
! 2. It removes the old content of `obj`.
! 3. It reads the number of groups.
! 4. It reads `NSD`, tag and name of each group.
!
! The number of elements and nodes of each group start at 0.
! The entity lists start empty.
!
! If the section is not found, `error` is not 0. Then `obj` holds no
! data and `obj%isInitiated` is `.FALSE.`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesRead_test_1.F90)
!
! See also: [[mshPhysicalNames_:GotoTag]]

INTERFACE
  MODULE SUBROUTINE pn_Read(obj, mshFile, error)
    CLASS(mshPhysicalNames_), INTENT(INOUT) :: obj
    !! the physical names
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the mesh file, open for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, otherwise the error code of [[mshPhysicalNames_:GotoTag]]
  END SUBROUTINE pn_Read
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Writes the `$PhysicalNames` section to a mesh file
!
! The routine writes nothing if `obj` is not initiated.
!
! 1. It writes the line `$PhysicalNames`.
! 2. It writes the number of groups.
! 3. It writes one line per group with `NSD`, tag and quoted name.
! 4. It writes the line `$EndPhysicalNames`.
!
! The file must be open for writing. The routine does not check this.
!
! If writing a line fails, debug builds raise an error through the
! exception handler. Release builds do not check this.
!
! Changes:
!   - 2026-12-15: The intent of `obj` is `IN`, it was `INOUT`
!   - 2026-12-15: Debug builds check every line of the section
!   - 2026-12-15: Release builds raise no error if a write fails
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Write_test_1.F90)
! - [test 2](|classes|MSHFile/examples/Write_test_2.F90)
!
! See also: [[mshPhysicalNames_:Read]]

INTERFACE
  MODULE SUBROUTINE pn_Write(obj, afile)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the mesh file to write to
  END SUBROUTINE pn_Write
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Prints the physical groups as markdown tables
!
! The routine prints nothing if `obj` is not initiated.
!
! 1. It prints `Msg` if `Msg` is not empty.
! 2. It prints a table with the serial number, `NSD`, tag, name,
!    number of elements and number of nodes of each group.
! 3. It prints a second table with the tag, the name and the entity tags
!    of each group. Commas separate the entity tags. The last column is
!    empty for a group without entities.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesDisplay_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshPhysicalNamesDisplay_test_2.F90)
!
! See also: [[mshPhysicalNames_:Read]]

INTERFACE
  MODULE SUBROUTINE pn_Display(obj, Msg, UnitNo)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    CHARACTER(*), INTENT(IN) :: Msg
    !! message printed before the tables
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: UnitNo
    !! unit to print on; default is standard output
  END SUBROUTINE pn_Display
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE pn_Display
END INTERFACE Display

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                  getTotalPhysicalEntities
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of physical groups
!
! Without `dim`, the function returns the number of all physical groups.
! It returns 0 if `obj` holds no data.
!
! With `dim`, it counts the groups of the listed dimensions.
! Each dimension adds its count once for every time it appears in `dim`.
! Values other than 0, 1, 2 and 3 add nothing.
!
! - 0 counts points.
! - 1 counts curves.
! - 2 counts surfaces.
! - 3 counts volumes.
!
! Returns:
!   ans : INTEGER(I4B) - number of physical groups
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getTotalPhysicalEntities_test_1.F90)
!
! See also: [[mshPhysicalNames_:getTotalPhysicalPoints]],
! [[mshPhysicalNames_:getTotalPhysicalCurves]]

INTERFACE
  MODULE PURE FUNCTION pn_getTotalPhysicalEntities(obj, dim) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: DIM(:)
    !! dimensions to count, each value in 0 to 3
    INTEGER(I4B) :: ans
    !! number of physical groups
  END FUNCTION pn_getTotalPhysicalEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                                     getTotalPhysicalPoints
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of physical points
!
! A physical point is a physical group with `NSD` equal to 0.
! The function returns 0 if `obj` holds no data.
!
! See also: [[mshPhysicalNames_:getTotalPhysicalEntities]]

INTERFACE
  MODULE PURE FUNCTION getTotalPhysicalPoints(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    INTEGER(I4B) :: ans
  END FUNCTION getTotalPhysicalPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                     getTotalPhysicalCurves
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of physical curves
!
! A physical curve is a physical group with `NSD` equal to 1.
! The function returns 0 if `obj` holds no data.
!
! See also: [[mshPhysicalNames_:getTotalPhysicalEntities]]

INTERFACE
  MODULE PURE FUNCTION getTotalPhysicalCurves(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    INTEGER(I4B) :: ans
  END FUNCTION getTotalPhysicalCurves
END INTERFACE

!----------------------------------------------------------------------------
!                                                  getTotalPhysicalSurfaces
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of physical surfaces
!
! A physical surface is a physical group with `NSD` equal to 2.
! The function returns 0 if `obj` holds no data.
!
! Returns:
!   ans : INTEGER(I4B) - number of physical surfaces
!
! See also: [[mshPhysicalNames_:getTotalPhysicalEntities]]

INTERFACE
  MODULE PURE FUNCTION getTotalPhysicalSurfaces(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B) :: ans
    !! number of physical surfaces
  END FUNCTION getTotalPhysicalSurfaces
END INTERFACE

!----------------------------------------------------------------------------
!                                                   getTotalPhysicalVolumes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of physical volumes
!
! A physical volume is a physical group with `NSD` equal to 3.
! The function returns 0 if `obj` holds no data.
!
! Returns:
!   ans : INTEGER(I4B) - number of physical volumes
!
! See also: [[mshPhysicalNames_:getTotalPhysicalEntities]]

INTERFACE
  MODULE PURE FUNCTION getTotalPhysicalVolumes(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B) :: ans
    !! number of physical volumes
  END FUNCTION getTotalPhysicalVolumes
END INTERFACE

!----------------------------------------------------------------------------
!                                                 getIndex@mshPhysicalNames
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the index of the physical group with a given name
!
! The index is the position of the group in the arrays of `obj`.
! If several groups share the name, the function returns the first one.
! It returns 0 if no group has the name or if `obj` holds no data.
!
! Returns:
!   ans : INTEGER(I4B) - index of the group, or 0
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesGetIndex_test_1.F90)
!
! See also: [[mshPhysicalNames_:getIndex]]

INTERFACE
  MODULE PURE FUNCTION pn_getIndex_a(obj, Name) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    TYPE(String), INTENT(IN) :: Name
    !! name of the physical group
    INTEGER(I4B) :: ans
    !! index of the group, 0 if not found
  END FUNCTION pn_getIndex_a
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the indices of the physical groups with given names
!
! Entry `i` of the result is the index of the group named `Name(i)`.
! It is 0 if no group has that name.
! All entries are 0 if `obj` holds no data.
!
! Returns:
!   ans : INTEGER(I4B) - one index per name, `SIZE(Name)` entries
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesGetIndex_test_1.F90)
!
! See also: [[mshPhysicalNames_:getIndex]]

INTERFACE
  MODULE PURE FUNCTION pn_getIndex_b(obj, Name) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    TYPE(String), INTENT(IN) :: Name(:)
    !! names of the physical groups
    INTEGER(I4B) :: ans(SIZE(Name))
    !! index of each group, 0 if not found
  END FUNCTION pn_getIndex_b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-20
! summary: Returns the index of the physical group with a dimension and tag
!
! The index is the position of the group in the arrays of `obj`.
! The group must match both `dim` and `tag`.
! If several groups match, the function returns the last one.
! It returns 0 if no group matches or if `obj` holds no data.
!
! The values of `dim` are:
!
! - 0 for a point,
! - 1 for a curve,
! - 2 for a surface,
! - 3 for a volume.
!
! Changes:
!   - 2026-12-15: Returns 0 if `obj` holds no data
!
! Returns:
!   ans : INTEGER(I4B) - index of the group, or 0
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesGetIndex_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshPhysicalNamesGetIndex_test_2.F90)
!
! See also: [[mshPhysicalNames_:getIndex]]

INTERFACE
  MODULE PURE FUNCTION pn_getIndex_c(obj, dim, tag) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: dim, tag
    !! `dim` is the dimension of the group, 0 to 3
    !! `tag` is the physical tag of the group
    INTEGER(I4B) :: ans
    !! index of the group, 0 if not found
  END FUNCTION pn_getIndex_c
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-20
! summary: Returns the indices of all physical groups of a dimension
!
! The result lists the positions, in increasing order, of the groups
! whose dimension is `dim`.
! The result is empty if no group has this dimension.
! This includes values of `dim` outside 0 to 3.
!
! The values of `dim` are:
!
! - 0 for points,
! - 1 for curves,
! - 2 for surfaces,
! - 3 for volumes.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable vector of indices
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesGetIndex_test_1.F90)
!
! See also: [[mshPhysicalNames_:getIndex]]

INTERFACE
  MODULE PURE FUNCTION pn_getIndex_d(obj, dim) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the groups, 0 to 3
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! indices of the groups with dimension `dim`
  END FUNCTION pn_getIndex_d
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-20
! summary: Returns the indices of the groups with a dimension and tags
!
! Entry `i` of the result is the index of the group with dimension `dim`
! and tag `tag(i)`.
! It is 0 if no group matches.
! All entries are 0 if `obj` holds no data.
!
! The values of `dim` are:
!
! - 0 for a point,
! - 1 for a curve,
! - 2 for a surface,
! - 3 for a volume.
!
! Changes:
!   - 2026-12-15: Returns zeros if `obj` holds no data
!
! Returns:
!   ans : INTEGER(I4B) - one index per tag, `SIZE(tag)` entries
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshPhysicalNamesGetIndex_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshPhysicalNamesGetIndex_test_2.F90)
!
! See also: [[mshPhysicalNames_:getIndex]]

INTERFACE
  MODULE PURE FUNCTION pn_getIndex_e(obj, dim, tag) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: dim, tag(:)
    !! `dim` is the dimension of the groups, 0 to 3
    !! `tag` holds the physical tags of the groups
    INTEGER(I4B) :: ans(SIZE(tag))
    !! index of each group, 0 if not found
  END FUNCTION pn_getIndex_e
END INTERFACE

!----------------------------------------------------------------------------
!                                                          getPhysicalNames
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the names of the physical groups
!
! Without `dim`, the function returns the names of all groups, in the
! order of the groups in `obj`.
!
! With `dim`, it returns the names of the groups of that dimension.
! The values of `dim` are 0 for points, 1 for curves, 2 for surfaces
! and 3 for volumes.
!
! The result is empty if `obj` holds no data.
! It is also empty if `dim` is not in 0 to 3.
!
! Changes:
!   - 2026-12-15: The result is empty if `obj` holds no data
!   - 2026-12-15: The result is empty if `dim` is not in 0 to 3
!
! Returns:
!   ans : TYPE(String) - allocatable vector of names
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getPhysicalNames_test_1.F90)
! - [test 2](|classes|MSHFile/examples/getPhysicalNames_test_2.F90)
! - [test 3](|classes|MSHFile/examples/getPhysicalNames_test_3.F90)
!
! See also: [[mshPhysicalNames_:getPhysicalPointNames]],
! [[mshPhysicalNames_:getPhysicalCurveNames]]

INTERFACE
  MODULE PURE FUNCTION pn_getPhysicalNames(obj, dim) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dim
    !! dimension of the groups, 0 to 3; default is all groups
    TYPE(String), ALLOCATABLE :: ans(:)
    !! names of the groups
  END FUNCTION pn_getPhysicalNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                      getPhysicalPointNames
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the names of the physical points
!
! A physical point is a physical group with `NSD` equal to 0.
! The result is empty if there is no physical point.
!
! Returns:
!   ans : TYPE(String) - allocatable vector of names
!
! See also: [[mshPhysicalNames_:getPhysicalNames]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalPointNames(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    TYPE(String), ALLOCATABLE :: ans(:)
    !! names of the physical points
  END FUNCTION getPhysicalPointNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                      getPhysicalCurveNames
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the names of the physical curves
!
! A physical curve is a physical group with `NSD` equal to 1.
! The result is empty if there is no physical curve.
!
! Returns:
!   ans : TYPE(String) - allocatable vector of names
!
! See also: [[mshPhysicalNames_:getPhysicalNames]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalCurveNames(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    TYPE(String), ALLOCATABLE :: ans(:)
    !! names of the physical curves
  END FUNCTION getPhysicalCurveNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                    getPhysicalSurfaceNames
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the names of the physical surfaces
!
! A physical surface is a physical group with `NSD` equal to 2.
! The result is empty if there is no physical surface.
!
! Returns:
!   ans : TYPE(String) - allocatable vector of names
!
! See also: [[mshPhysicalNames_:getPhysicalNames]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalSurfaceNames(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    TYPE(String), ALLOCATABLE :: ans(:)
    !! names of the physical surfaces
  END FUNCTION getPhysicalSurfaceNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                     getPhysicalVolumeNames
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the names of the physical volumes
!
! A physical volume is a physical group with `NSD` equal to 3.
! The result is empty if there is no physical volume.
!
! Returns:
!   ans : TYPE(String) - allocatable vector of names
!
! See also: [[mshPhysicalNames_:getPhysicalNames]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalVolumeNames(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    TYPE(String), ALLOCATABLE :: ans(:)
    !! names of the physical volumes
  END FUNCTION getPhysicalVolumeNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                           getPhysicalTags
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the tags of the physical groups
!
! Without `dim`, the function returns the tags of all groups, in the
! order of the groups in `obj`.
!
! With `dim`, it returns the tags of the groups of that dimension.
! The values of `dim` are 0 for points, 1 for curves, 2 for surfaces
! and 3 for volumes.
!
! The result is empty if `obj` holds no data.
! It is also empty if `dim` is not in 0 to 3.
!
! Changes:
!   - 2026-12-15: The result is empty if `obj` holds no data
!   - 2026-12-15: The result is empty if `dim` is not in 0 to 3
!
! Returns:
!   ans : INTEGER(I4B) - allocatable vector of tags
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getPhysicalTags_test_1.F90)
! - [test 2](|classes|MSHFile/examples/getPhysicalNames_test_2.F90)
! - [test 3](|classes|MSHFile/examples/getPhysicalTags_test_2.F90)
!
! See also: [[mshPhysicalNames_:getPhysicalPointTags]],
! [[mshPhysicalNames_:getPhysicalCurveTags]]

INTERFACE
  MODULE PURE FUNCTION pn_getPhysicalTags(obj, dim) RESULT(Ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dim
    !! dimension of the groups, 0 to 3; default is all groups
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! tags of the groups
  END FUNCTION pn_getPhysicalTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                      getPhysicalPointTags
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the tags of the physical points
!
! A physical point is a physical group with `NSD` equal to 0.
! The tags follow the order of the groups in `obj`.
! The result is empty if there is no physical point.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable vector of tags
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getPhysicalTags_test_1.F90)
!
! See also: [[mshPhysicalNames_:getPhysicalTags]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalPointTags(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! tags of the physical points
  END FUNCTION getPhysicalPointTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                      getPhysicalCurveTags
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the tags of the physical curves
!
! A physical curve is a physical group with `NSD` equal to 1.
! The tags follow the order of the groups in `obj`.
! The result is empty if there is no physical curve.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable vector of tags
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getPhysicalTags_test_1.F90)
!
! See also: [[mshPhysicalNames_:getPhysicalTags]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalCurveTags(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! tags of the physical curves
  END FUNCTION getPhysicalCurveTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                    getPhysicalSurfaceTags
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the tags of the physical surfaces
!
! A physical surface is a physical group with `NSD` equal to 2.
! The tags follow the order of the groups in `obj`.
! The result is empty if there is no physical surface.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable vector of tags
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getPhysicalTags_test_1.F90)
!
! See also: [[mshPhysicalNames_:getPhysicalTags]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalSurfaceTags(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! tags of the physical surfaces
  END FUNCTION getPhysicalSurfaceTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                     getPhysicalVolumeTags
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the tags of the physical volumes
!
! A physical volume is a physical group with `NSD` equal to 3.
! The tags follow the order of the groups in `obj`.
! The result is empty if there is no physical volume.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable vector of tags
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getPhysicalTags_test_1.F90)
!
! See also: [[mshPhysicalNames_:getPhysicalTags]]

INTERFACE
  MODULE PURE FUNCTION getPhysicalVolumeTags(obj) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! tags of the physical volumes
  END FUNCTION getPhysicalVolumeTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    WhoAmI
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the kind of a physical group as a string
!
! The kind depends on `NSD` of group `I`.
! It is `"PhysicalPoint"`, `"PhysicalCurve"`, `"PhysicalSurface"` or
! `"PhysicalVolume"` for `NSD` equal to 0, 1, 2 or 3.
!
! It is an empty string for any other `NSD`.
!
! Changes:
!   - 2026-12-15: Returns an empty string if `NSD` is not in 0 to 3
!
! Returns:
!   ans : TYPE(String) - kind of the group
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/WhoAmI_test_1.F90)
! - [test 2](|classes|MSHFile/examples/WhoAmI_test_2.F90)
!
! See also: [[mshPhysicalNames_:OutputFileName]]

INTERFACE
  MODULE PURE FUNCTION pn_WhoAmI(obj, I) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: I
    !! index of the group, 1 to the number of groups
    TYPE(String) :: ans
    !! kind of the group
  END FUNCTION pn_WhoAmI
END INTERFACE

!----------------------------------------------------------------------------
!                                                            OutputFileName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the name of the output file of a physical group
!
! The name has the form `path/name_kind_group.ext`.
! Here `path`, `name` and `ext` are the parts of the name of `mshFile`.
! The `kind` is the result of `WhoAmI` for group `indx`.
! The `group` is the name of that group.
!
! The function builds the name. It does not create the file.
!
! Returns:
!   ans : TYPE(String) - name of the output file
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/OutputFileName_test_1.F90)
!
! See also: [[mshPhysicalNames_:WhoAmI]]

INTERFACE
  MODULE PURE FUNCTION pn_OutputFileName(obj, mshFile, indx) RESULT(ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    CLASS(TxtFile_), INTENT(IN) :: mshFile
    !! the mesh file, which gives the path, name and extension
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the group, 1 to the number of groups
    TYPE(String) :: ans
    !! name of the output file
  END FUNCTION pn_OutputFileName
END INTERFACE

!----------------------------------------------------------------------------
!                                                           AppendEntities
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Appends entity tags to a physical group
!
! Adds the tags in `EntityTag` to the end of the entity list of
! group `indx`. The tags already in the list stay.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/AppendEntities_test_1.F90)

INTERFACE
  MODULE SUBROUTINE pn_AppendEntities(obj, indx, Entitytag)
    CLASS(mshPhysicalNames_), INTENT(INOUT) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: EntityTag(:)
    !! entity tags to append
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the group, 1 to the number of groups
  END SUBROUTINE pn_AppendEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                                            IncNumElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Increases the number of elements of a physical group
!
! Adds `incr` to the element count of group `indx`.
! The default of `incr` is 1.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/IncNumElements_test_1.F90)
!
! See also: [[mshPhysicalNames_:getNumElements]]

INTERFACE
  MODULE PURE SUBROUTINE pn_IncNumElements(obj, indx, incr)
    CLASS(mshPhysicalNames_), INTENT(INOUT) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the group, 1 to the number of groups
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: incr
    !! amount to add, default 1
  END SUBROUTINE pn_IncNumElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                                getEntities
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the entity tags of a physical group
!
! Returns the tags of the geometric entities in group `indx`.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE(:) - entity tags of the group
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/AppendEntities_test_1.F90)
!
! See also: [[mshPhysicalNames_:AppendEntities]]

INTERFACE
  MODULE PURE FUNCTION pn_getEntities(obj, indx) RESULT(Ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the group, 1 to the number of groups
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! entity tags of the group
  END FUNCTION pn_getEntities
END INTERFACE

!----------------------------------------------------------------------------
!                                                            IncNumNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Increases the number of nodes of a physical group
!
! Adds `incr` to the node count of group `indx`.
! The default of `incr` is 1.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/IncNumNodes_test_1.F90)
!
! See also: [[mshPhysicalNames_:getNumNodes]],
! [[mshPhysicalNames_:setNumNodes]]

INTERFACE
  MODULE PURE SUBROUTINE pn_IncNumNodes(obj, indx, incr)
    CLASS(mshPhysicalNames_), INTENT(INOUT) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the group, 1 to the number of groups
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: incr
    !! amount to add, default 1
  END SUBROUTINE pn_IncNumNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getNSD
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the spatial dimension of every physical group
!
! Returns an array with one entry per group.
! Entry `k` is the spatial dimension of group `k`.
! The array is empty if `obj` holds no data.
!
! Changes:
!   - 2026-12-15: The result is empty if `obj` holds no data
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE(:) - spatial dimensions
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/getNSD_test_1.F90)
! - [test 2](|classes|MSHFile/examples/getPhysicalNames_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION pn_getNSD(obj) RESULT(Ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! spatial dimension of each group
  END FUNCTION pn_getNSD
END INTERFACE

!----------------------------------------------------------------------------
!                                                            getNumElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of elements of every physical group
!
! Returns an array with one entry per group.
! Entry `k` is the element count of group `k`.
! The array is empty if `obj` holds no data.
!
! Changes:
!   - 2026-12-15: The result is empty if `obj` holds no data
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE(:) - element counts
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/IncNumElements_test_1.F90)
! - [test 2](|classes|MSHFile/examples/getPhysicalNames_test_2.F90)
!
! See also: [[mshPhysicalNames_:IncNumElements]]

INTERFACE
  MODULE PURE FUNCTION pn_getNumElements(obj) RESULT(Ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! number of elements in each group
  END FUNCTION pn_getNumElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                               getNumNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of nodes of every physical group
!
! Returns an array with one entry per group.
! Entry `k` is the node count of group `k`.
! The array is empty if `obj` holds no data.
!
! Changes:
!   - 2026-12-15: The result is empty if `obj` holds no data
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE(:) - node counts
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/IncNumNodes_test_1.F90)
! - [test 2](|classes|MSHFile/examples/setNumNodes_test_1.F90)
! - [test 3](|classes|MSHFile/examples/getPhysicalNames_test_2.F90)
!
! See also: [[mshPhysicalNames_:IncNumNodes]],
! [[mshPhysicalNames_:setNumNodes]]

INTERFACE
  MODULE PURE FUNCTION pn_getNumNodes(obj) RESULT(Ans)
    CLASS(mshPhysicalNames_), INTENT(IN) :: obj
    !! the physical names
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! number of nodes in each group
  END FUNCTION pn_getNumNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                               setNumNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the number of nodes of a physical group
!
! Replaces the node count of group `indx` with `numNode`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/setNumNodes_test_1.F90)
!
! See also: [[mshPhysicalNames_:IncNumNodes]]

INTERFACE
  MODULE PURE SUBROUTINE pn_setNumNodes(obj, indx, numNode)
    CLASS(mshPhysicalNames_), INTENT(INOUT) :: obj
    !! the physical names
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the group, 1 to the number of groups
    INTEGER(I4B), INTENT(IN) :: numNode
    !! new number of nodes
  END SUBROUTINE pn_setNumNodes
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE mshPhysicalNames_Class
