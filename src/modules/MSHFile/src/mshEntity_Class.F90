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
! date: 2021-06-09
! summary: Data structure and methods for the entities of an MSH4 file
!
! This module defines [[mshEntity_]]. It stores one entity of the
! `$Entities` section of a Gmsh MSH4 file. An entity is a point, a curve,
! a surface or a volume. The type also holds the nodes and elements that
! belong to the entity. [[mshEntityPointer_]] holds a pointer to an
! entity.

MODULE mshEntity_Class
USE BaseType
USE GlobalData
USE TxtFile_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "mshEntity_Class"
PUBLIC :: mshEntity_
PUBLIC :: mshEntityPointer_
PUBLIC :: DEALLOCATE
PUBLIC :: Display
PUBLIC :: GetIndex

!----------------------------------------------------------------------------
!                                                                 mshEntity_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: One mesh entity of an MSH4 file
!
! An entity is a point, a curve, a surface or a volume of the Gmsh
! geometry. The type holds the entity tag, its bounding entities, its
! physical tags and its bounding box. After MSHFile reads the node and
! element blocks, it also holds its nodes, elements and connectivity.
!
! The components are private. Use the type-bound procedures to read and
! change them.

TYPE :: mshEntity_
  PRIVATE
  INTEGER(I4B) :: uid = 0
    !! tag of the entity
  INTEGER(I4B) :: xiDim = 0
    !! dimension: 0 for point, 1 for curve, 2 for surface, 3 for volume
  INTEGER(I4B) :: elemType = 0
    !! element type of the elements of the entity
  INTEGER(I4B), ALLOCATABLE :: physicalTag(:)
    !! physical tags of the entity
  INTEGER(I4B), ALLOCATABLE :: intNodeNumber(:)
    !! numbers of the nodes that belong to the entity
  INTEGER(I4B), ALLOCATABLE :: elemNumber(:)
    !! numbers of the elements that belong to the entity
  INTEGER(I4B), ALLOCATABLE :: connectivity(:, :)
    !! node numbers of the elements, one column per element
  INTEGER(I4B), ALLOCATABLE :: boundingEntity(:)
    !! tags of the bounding entities
  REAL(DFP) :: minX = 0.0_DFP
    !! smallest x coordinate of the bounding box
  REAL(DFP) :: minY = 0.0_DFP
    !! smallest y coordinate of the bounding box
  REAL(DFP) :: minZ = 0.0_DFP
    !! smallest z coordinate of the bounding box
  REAL(DFP) :: maxX = 0.0_DFP
    !! largest x coordinate of the bounding box
  REAL(DFP) :: maxY = 0.0_DFP
    !! largest y coordinate of the bounding box
  REAL(DFP) :: maxZ = 0.0_DFP
    !! largest z coordinate of the bounding box
  REAL(DFP) :: x = 0.0_DFP
    !! x coordinate, set for a point entity
  REAL(DFP) :: y = 0.0_DFP
    !! y coordinate, set for a point entity
  REAL(DFP) :: z = 0.0_DFP
    !! z coordinate, set for a point entity
  REAL(DFP), ALLOCATABLE :: nodeCoord(:, :)
    !! coordinates of the nodes, size 3 by the number of nodes

CONTAINS
  PRIVATE
  FINAL :: ent_Final
      !! Finalizer
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => ent_Deallocate
    !! deallocates the data
  PROCEDURE, PUBLIC, PASS(obj) :: GotoTag => ent_GotoTag
    !! moves the file position to the `$Entities` section
  PROCEDURE, PUBLIC, PASS(obj) :: WRITE => ent_Write
    !! writes the entity line to a file
  PROCEDURE, PUBLIC, PASS(obj) :: WriteNodeBlock => ent_WriteNodeBlock
    !! writes the node block of the entity to a file
  PROCEDURE, PUBLIC, PASS(obj) :: WriteElementBlock => ent_WriteElementBlock
    !! writes the element block of the entity to a file
  PROCEDURE, PUBLIC, PASS(Obj) :: Display => ent_Display
    !! displays the content
  PROCEDURE, PUBLIC, PASS(Obj) :: READ => ent_Read
    !! reads a point, curve, surface or volume entity
  PROCEDURE, PUBLIC, PASS( obj ) :: getTotalPhysicalTags => ent_getTotalPhysicalTags
    !! returns the number of physical tags
  PROCEDURE, PUBLIC, PASS( obj ) :: getTotalBoundingTags => ent_getTotalBoundingTags
    !! returns the number of bounding entities
  PROCEDURE, PUBLIC, PASS(obj) :: getTotalElements => ent_getTotalElements
    !! returns the number of elements
  PROCEDURE, PUBLIC, PASS(obj) :: getTotalIntNodes => ent_getTotalIntNodes
    !! returns the number of nodes
  PROCEDURE, PUBLIC, PASS(Obj) :: getPhysicalTag => ent_getPhysicalTag
    !! returns the physical tags
  PROCEDURE, PUBLIC, PASS(Obj) :: setIntNodeNumber => ent_setIntNodeNumber
    !! sets the node numbers
  PROCEDURE, PUBLIC, PASS(Obj) :: setNodeCoord => ent_setNodeCoord
    !! sets the node coordinates
  PROCEDURE, PUBLIC, PASS(Obj) :: setElemType => ent_setElemType
    !! sets the element type
  PROCEDURE, PUBLIC, PASS(Obj) :: setElemNumber => ent_setElemNumber
    !! sets the element numbers
  PROCEDURE, PUBLIC, PASS(Obj) :: setConnectivity => ent_setConnectivity
    !! sets the element connectivity
  PROCEDURE, PUBLIC, PASS(Obj) :: getUid => ent_getUid
    !! returns the tag of the entity
  PROCEDURE, PUBLIC, PASS(Obj) :: getXiDim => ent_getXiDim
    !! returns the dimension of the entity
  PROCEDURE, PUBLIC, PASS(Obj) :: getElemType => ent_getElemType
    !! returns the element type
  PROCEDURE, PUBLIC, PASS(Obj) :: getMinX => ent_getMinX
    !! returns the smallest x coordinate
  PROCEDURE, PUBLIC, PASS(Obj) :: getMinY => ent_getMinY
    !! returns the smallest y coordinate
  PROCEDURE, PUBLIC, PASS(Obj) :: getMinZ => ent_getMinZ
    !! returns the smallest z coordinate
  PROCEDURE, PUBLIC, PASS(Obj) :: getMaxX => ent_getMaxX
    !! returns the largest x coordinate
  PROCEDURE, PUBLIC, PASS(Obj) :: getMaxY => ent_getMaxY
    !! returns the largest y coordinate
  PROCEDURE, PUBLIC, PASS(Obj) :: getMaxZ => ent_getMaxZ
    !! returns the largest z coordinate
  PROCEDURE, PUBLIC, PASS(Obj) :: getX => ent_getX
    !! returns the x coordinate of a point entity
  PROCEDURE, PUBLIC, PASS(Obj) :: getY => ent_getY
    !! returns the y coordinate of a point entity
  PROCEDURE, PUBLIC, PASS(Obj) :: getZ => ent_getZ
    !! returns the z coordinate of a point entity
  PROCEDURE, PUBLIC, PASS(Obj) :: getNodeCoord => ent_getNodeCoord
    !! returns the node coordinates
  PROCEDURE, PUBLIC, PASS(Obj) :: getIntNodeNumber => ent_getIntNodeNumber
    !! returns the node numbers
  PROCEDURE, PUBLIC, PASS(Obj) :: getElemNumber => ent_getElemNumber
    !! returns the element numbers
  PROCEDURE, PUBLIC, PASS(Obj) :: getBoundingEntity => ent_getBoundingEntity
    !! returns the tags of the bounding entities
  PROCEDURE, PASS(Obj) :: ent_getConnectivity_a, ent_getConnectivity_b
    GENERIC, PUBLIC :: getConnectivity => ent_getConnectivity_a, ent_getConnectivity_b
    !! returns the connectivity of one element or of all elements
END TYPE mshEntity_

!----------------------------------------------------------------------------
!                                                               TypeMshEntity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant [[mshEntity_]] that holds the default values
!
! All scalar components have their default values.
! The array components are not allocated.

TYPE(mshEntity_), PUBLIC, PARAMETER :: &
  & TypeMshEntity = &
  & mshEntity_( &
    & PhysicalTag=NULL(), &
    & IntNodeNumber=NULL(), &
    & ElemNumber=NULL(), &
    & Connectivity=NULL(), &
    & NodeCoord=NULL(), &
    & BoundingEntity=NULL())

!----------------------------------------------------------------------------
!                                                          mshEntityPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a [[mshEntity_]]
!
! Use this type to build arrays of pointers to entities.

TYPE :: mshEntityPointer_
  CLASS(mshEntity_), POINTER :: Ptr => NULL()
    !! pointer to the entity, null by default
END TYPE mshEntityPointer_


!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[mshEntity_]]
!
! Releases all data held by `obj`. It calls `Deallocate`.
!
! See also: [[ent_Deallocate]]

INTERFACE
  MODULE SUBROUTINE ent_Final(obj)
    TYPE(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to finalize
  END SUBROUTINE ent_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Resets a [[mshEntity_]] and frees its arrays
!
! Sets the scalar components of `obj` to zero. These are the tag, the
! dimension, the element type, the bounding box and the point coordinates.
!
! It then frees each allocatable component that holds data. These
! are the physical tags, the node numbers, the element numbers, the
! connectivity, the bounding entities and the node coordinates.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityDeallocate_test_1.F90)

INTERFACE DEALLOCATE
  MODULE SUBROUTINE ent_Deallocate(obj)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to reset
  END SUBROUTINE ent_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                         GotoTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Moves the file position to the `$Entities` section of a msh file
!
! Rewinds `mshFile` and reads it line by line until it finds the line
! `$Entities`. The next read then returns the first line of the entity
! data. Blanks before the tag and a carriage return after it have no
! effect.
!
! The file must be open and readable. Otherwise the routine raises an
! error and returns `error = -1`.
!
! The routine reads the file at most once. If it reaches the end of the
! file or a read fails, it raises an error and returns `error = -2`.
!
! Changes:
!   - 2026-12-15: Accepts leading blanks and CRLF line ends
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityGotoTag_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshEntityGotoTag_test_2.F90)
! - [test 3](|classes|MSHFile/examples/el_GotoTag_test_2.F90)
!   with leading blanks and CRLF line ends

INTERFACE
  MODULE SUBROUTINE ent_GotoTag(obj, mshFile, error)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity, not used
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, opened for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, -1 if the file is not ready, -2 if `$Entities`
    !! is not found
  END SUBROUTINE ent_GotoTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Writes the entity line of the `$Entities` section
!
! Writes one line to `afile`. The format depends on `dim`.
!
! 1. For `dim = 0`, the line holds the tag, the point coordinates, the
!    number of physical tags and the physical tags.
! 2. For `dim = 1, 2, 3`, the line holds the tag, the bounding box,
!    the number of physical tags and the physical tags. It then holds
!    the number of bounding entities and the bounding entities.
!
! The routine writes an unallocated list as a count of 0. For any other
! value of `dim`, it writes nothing.
!
! Changes:
!   - 2026-12-15: The intent of `obj` is `IN`, it was `INOUT`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityWrite_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshEntityWrite_test_2.F90)

INTERFACE
  MODULE SUBROUTINE ent_Write(obj, afile, dim)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity to write
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the output file, opened for writing
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the entity: 0 point, 1 curve, 2 surface, 3 volume
  END SUBROUTINE ent_Write
END INTERFACE

!----------------------------------------------------------------------------
!                                                      WriteNodeBlock
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Writes the node block of an entity
!
! Writes the node block of `obj` to `afile` in the msh format.
!
! 1. A header line holds `obj%xidim`, `obj%uid`, 0 and the number of
!    nodes of the entity.
! 2. One line per node holds the node number.
! 3. One line per node holds the three coordinates of the node.
!
! If `obj%intNodeNumber` is not allocated, the routine writes the
! header line and nothing else.
!
! @note
! If the entity has nodes, `obj%nodeCoord` must have 3 rows and one
! column per node. Release builds do not check this.
! @endnote
!
! Changes:
!   - 2026-12-15: Removed the unused argument `dim`
!   - 2026-12-15: The intent of `obj` is `IN`, it was `INOUT`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/WriteNodeBlock_test_1.F90)
! - [test 2](|classes|MSHFile/examples/WriteNodeBlock_test_2.F90)
! - [test 3](|classes|MSHFile/examples/mshEntityWrite_test_2.F90)

INTERFACE
  MODULE SUBROUTINE ent_WriteNodeBlock(obj, afile)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity to write
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the output file, opened for writing
  END SUBROUTINE ent_WriteNodeBlock
END INTERFACE

!----------------------------------------------------------------------------
!                                                      WriteElementBlock
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Writes the element block of an entity
!
! Writes the element block of `obj` to `afile` in the msh format.
!
! 1. A header line holds `obj%xidim`, `obj%uid`, `obj%elemType` and the
!    number of elements.
! 2. One line per element holds the element number, followed by its
!    node numbers from `obj%connectivity`.
!
! The routine writes nothing if `obj%elemNumber` is not allocated or is
! empty.
!
! @note
! If the entity has elements, `obj%connectivity` must have one column
! per element. Release builds do not check this.
! @endnote
!
! Changes:
!   - 2026-12-15: Removed the unused argument `dim`
!   - 2026-12-15: The intent of `obj` is `IN`, it was `INOUT`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/WriteElementBlock_test_1.F90)
! - [test 2](|classes|MSHFile/examples/WriteElementBlock_test_2.F90)
! - [test 3](|classes|MSHFile/examples/mshEntityWrite_test_2.F90)

INTERFACE
  MODULE SUBROUTINE ent_WriteElementBlock(obj, afile)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity to write
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the output file, opened for writing
  END SUBROUTINE ent_WriteElementBlock
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Prints the content of a [[mshEntity_]]
!
! Prints `Msg` and then the content of `obj`. The output has these parts.
!
! 1. The tag and the type of the entity.
! 2. The point coordinates for a point. The bounding box and the
!    bounding entities for a curve, a surface or a volume.
! 3. The physical tags.
! 4. The node numbers and the node coordinates.
! 5. The element numbers and the connectivity.
!
! The routine skips each array that is not allocated. For example, a
! closed curve can have no bounding entities.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityDisplay_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshEntityDisplay_test_2.F90)

INTERFACE Display
  MODULE SUBROUTINE ent_Display(obj, Msg, UnitNo)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity to print
    CHARACTER(*), INTENT(IN) :: Msg
    !! title printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: UnitNo
    !! unit number of the output; `Display` chooses the default
  END SUBROUTINE ent_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Reads one entity from the `$Entities` section of a msh file
!
! Reads the entity line of the given dimension into `obj`.
!
! The routine reads the line at the current position of `mshFile`.
! To read the first entity, call `GotoTag` and then read the line with
! the four entity counts. After that, each call reads the next entity.
!
! For any value of `dim` outside 0 to 3, the routine reads nothing.
!
! The number of physical tags and of bounding entities has no limit.
! If the line is too short, the routine raises an error, returns a
! negative `error` and does not change `obj`.
!
! Changes:
!   - 2026-12-15: Removed the argument `readTag`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshEntityRead_test_2.F90)
!
! See also: [[ReadPointEntity]], [[ReadCurveEntity]],
! [[ReadSurfaceEntity]], [[ReadVolumeEntity]], [[ent_GotoTag]]

INTERFACE
  MODULE SUBROUTINE ent_Read(obj, mshFile, dim, error)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to fill
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, opened for reading
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension of the entity: 0 point, 1 curve, 2 surface, 3 volume
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, nonzero on failure
  END SUBROUTINE ent_Read
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ReadPointEntity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Reads a point entity from a msh file
!
! Reads one point line into `obj` and sets `obj%xiDim` to 0.
! The line holds the tag, the coordinates `x`, `y`, `z`, the number of
! physical tags and the physical tags.
!
! The routine reads the line at the current position of `mshFile`.
!
! If the line is too short, the routine raises an error, returns a
! negative `error` and does not change `obj`.
! The value -1 means too few entries for the coordinates.
! The value -2 means too few entries for the physical tags.
!
! Changes:
!   - 2026-12-15: Removed the argument `readTag`
!
! See also: [[ent_Read]], [[ReadCurveEntity]]

INTERFACE
  MODULE SUBROUTINE ReadPointEntity(obj, mshFile, error)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to fill
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, opened for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, a negative value on failure
  END SUBROUTINE ReadPointEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ReadCurveEntity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Reads a curve entity from a msh file
!
! Reads one curve line into `obj` and sets `obj%xiDim` to 1.
! The line holds the tag and the bounding box. It then holds the number
! of physical tags and the physical tags. It ends with the number of
! bounding points and the bounding points.
!
! The routine reads the line at the current position of `mshFile`.
!
! If the line is too short, the routine raises an error, returns a
! negative `error` and does not change `obj`.
! The value -1 means too few entries for the box.
! The value -2 means too few entries for the physical tags.
! The value -3 means too few entries for the bounding points.
!
! Changes:
!   - 2026-12-15: Removed the argument `readTag`
!
! See also: [[ent_Read]], [[ReadSurfaceEntity]]

INTERFACE
  MODULE SUBROUTINE ReadCurveEntity(obj, mshFile, error)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to fill
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, opened for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, a negative value on failure
  END SUBROUTINE ReadCurveEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                               ReadSurfaceEntity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Reads a surface entity from a msh file
!
! Reads one surface line into `obj` and sets `obj%xiDim` to 2.
! The line holds the tag and the bounding box. It then holds the number
! of physical tags and the physical tags. It ends with the number of
! bounding curves and the bounding curves.
!
! The routine reads the line at the current position of `mshFile`.
!
! If the line is too short, the routine raises an error, returns a
! negative `error` and does not change `obj`.
! The value -1 means too few entries for the box.
! The value -2 means too few entries for the physical tags.
! The value -3 means too few entries for the bounding curves.
!
! Changes:
!   - 2026-12-15: Removed the argument `readTag`
!
! See also: [[ent_Read]], [[ReadVolumeEntity]]

INTERFACE
  MODULE SUBROUTINE ReadSurfaceEntity(obj, mshFile, error)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to fill
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, opened for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, a negative value if the line is too short
  END SUBROUTINE ReadSurfaceEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                                ReadVolumeEntity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Reads a volume entity from a msh file
!
! Reads one volume line into `obj` and sets `obj%xiDim` to 3.
! The line holds the tag and the bounding box. It then holds the number
! of physical tags and the physical tags. It ends with the number of
! bounding surfaces and the bounding surfaces.
!
! The routine reads the line at the current position of `mshFile`.
!
! If the line is too short, the routine raises an error, returns a
! negative `error` and does not change `obj`.
! The value -1 means too few entries for the box.
! The value -2 means too few entries for the physical tags.
! The value -3 means too few entries for the bounding surfaces.
!
! Changes:
!   - 2026-12-15: Removed the argument `readTag`
!
! See also: [[ent_Read]], [[ReadSurfaceEntity]]

INTERFACE
  MODULE SUBROUTINE ReadVolumeEntity(obj, mshFile, error)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to fill
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, opened for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, a negative value if the line is too short
  END SUBROUTINE ReadVolumeEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                                         getIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Finds the position of an entity with a given tag in an array
!
! Returns the position of the first entity in `mshEntities` whose tag
! equals `Uid`. It returns 0 if no entity has that tag.
!
! Returns:
!   ans : INTEGER(I4B) - position in `mshEntities`, or 0 if not found
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetIndex_test_1.F90)

INTERFACE GetIndex
  MODULE PURE FUNCTION ent_getIndex(mshEntities, Uid) RESULT(ans)
    TYPE(mshEntity_), INTENT(IN) :: mshEntities(:)
    !! the list of entities to search
    INTEGER(I4B), INTENT(IN) :: Uid
    !! the tag to look for
    INTEGER(I4B) :: ans
    !! position of the entity, 0 if not found
  END FUNCTION ent_getIndex
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                getTotalPhysicalTags
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of physical tags of an entity
!
! Returns the size of `obj%physicalTag`. It returns 0 if the array is
! not allocated.
!
! Returns:
!   ans : INTEGER(I4B) - number of physical tags

INTERFACE
  MODULE PURE FUNCTION ent_getTotalPhysicalTags(obj) RESULT(ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B) :: ans
    !! number of physical tags
  END FUNCTION ent_getTotalPhysicalTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                getTotalBoundingTags
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of bounding entities of an entity
!
! Returns the size of `obj%boundingEntity`. It returns 0 if the array
! is not allocated.
!
! Returns:
!   ans : INTEGER(I4B) - number of bounding entities

INTERFACE
  MODULE PURE FUNCTION ent_getTotalBoundingTags(obj) RESULT(ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B) :: ans
    !! number of bounding entities
  END FUNCTION ent_getTotalBoundingTags
END INTERFACE

!----------------------------------------------------------------------------
!                                                    TotalElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of elements of an entity
!
! Returns the size of `obj%elemNumber`. It returns 0 if the array is
! not allocated.
!
! Returns:
!   ans : INTEGER(I4B) - number of elements

INTERFACE
  MODULE PURE FUNCTION ent_getTotalElements(obj) RESULT(ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B) :: ans
    !! number of elements
  END FUNCTION ent_getTotalElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                    getTotalNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-10
! summary: Returns the number of nodes of an entity
!
! Returns the size of `obj%intNodeNumber`. It returns 0 if the array is
! not allocated.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes

INTERFACE
  MODULE PURE FUNCTION ent_getTotalIntNodes(obj) RESULT(ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B) :: ans
    !! number of nodes
  END FUNCTION ent_getTotalIntNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                           getPhysicalTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the physical tags of an entity
!
! Returns a copy of `obj%physicalTag`. It returns an array of size 0 if
! the entity has no physical tags.
!
! Returns:
!   Ans : INTEGER(I4B), ALLOCATABLE - the physical tags

INTERFACE
  MODULE PURE FUNCTION ent_getPhysicalTag(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! the physical tags
  END FUNCTION ent_getPhysicalTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                            setIntNodeNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the node numbers of an entity
!
! Copies `IntNodeNumber` into `obj%intNodeNumber`.
! The array takes the size of `IntNodeNumber`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetIntNodeNumber_test_1.F90)
!
! See also: [[ent_setNodeCoord]]

INTERFACE
  MODULE PURE SUBROUTINE ent_setIntNodeNumber(obj, IntNodeNumber)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to change
    INTEGER(I4B), INTENT(IN) :: IntNodeNumber(:)
    !! node numbers of the entity
  END SUBROUTINE ent_setIntNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                             setNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the node coordinates of an entity
!
! Copies `NodeCoord` into `obj%nodeCoord`.
! The array takes the shape of `NodeCoord`.
!
! @note
! The node writers expect `NodeCoord(1:3, i)` to hold the `x`, `y` and
! `z` coordinates of the node `i`.
! @endnote
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntitySetNodeCoord_test_1.F90)
!
! See also: [[ent_setIntNodeNumber]]

INTERFACE
  MODULE PURE SUBROUTINE ent_setNodeCoord(obj, NodeCoord)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to change
    REAL(DFP), INTENT(IN) :: NodeCoord(:, :)
    !! coordinates, one column per node, 3 rows
  END SUBROUTINE ent_setNodeCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                                setElemType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the element type of an entity
!
! Copies `ElemType` into `obj%elemType`.
! The value is the element type number of the msh format.
! The routine does not check it.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetElemType_test_1.F90)
!
! See also: [[ent_getElemType]]

INTERFACE
  MODULE PURE SUBROUTINE ent_setElemType(obj, ElemType)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to change
    INTEGER(I4B), INTENT(IN) :: ElemType
    !! element type number of the msh format
  END SUBROUTINE ent_setElemType
END INTERFACE

!----------------------------------------------------------------------------
!                                                             setElemNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the element numbers of an entity
!
! Copies `ElemNumber` into `obj%elemNumber`.
! The array takes the size of `ElemNumber`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetElemNumber_test_1.F90)
!
! See also: [[ent_setConnectivity]]

INTERFACE
  MODULE PURE SUBROUTINE ent_setElemNumber(obj, ElemNumber)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to change
    INTEGER(I4B), INTENT(IN) :: ElemNumber(:)
    !! element numbers of the entity
  END SUBROUTINE ent_setElemNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                            setConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the element connectivity of an entity
!
! Copies `Connectivity` into `obj%connectivity`.
! The array takes the shape of `Connectivity`.
! Column `i` holds the node numbers of the element `i`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetConnectivity_test_1.F90)
!
! See also: [[ent_setElemNumber]]

INTERFACE
  MODULE PURE SUBROUTINE ent_setConnectivity(obj, Connectivity)
    CLASS(mshEntity_), INTENT(INOUT) :: obj
    !! the entity to change
    INTEGER(I4B), INTENT(IN) :: Connectivity(:, :)
    !! node numbers, one column per element
  END SUBROUTINE ent_setConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getUid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the tag of an entity
!
! Returns `obj%uid`, the tag of the entity in the msh file.
!
! Returns:
!   ans : INTEGER(I4B) - the entity tag
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getXiDim]]

INTERFACE
  MODULE PURE FUNCTION ent_getUid(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B) :: ans
    !! the entity tag
  END FUNCTION ent_getUid
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getXiDim
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the dimension of an entity
!
! Returns `obj%xiDim`.
! The value is 0 for a point, 1 for a curve, 2 for a surface and 3 for
! a volume.
!
! Returns:
!   ans : INTEGER(I4B) - the entity dimension
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getUid]]

INTERFACE
  MODULE PURE FUNCTION ent_getXidim(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B) :: ans
    !! the entity dimension
  END FUNCTION ent_getXidim
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getElemType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the element type of an entity
!
! Returns `obj%elemType`, the element type number of the msh format.
!
! Returns:
!   ans : INTEGER(I4B) - the element type number
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetElemType_test_1.F90)
!
! See also: [[ent_setElemType]]

INTERFACE
  MODULE PURE FUNCTION ent_getElemType(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B) :: ans
    !! the element type number
  END FUNCTION ent_getElemType
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getMinX
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the smallest x coordinate of an entity
!
! Returns `obj%minX`.
! This is the lower x bound of the entity bounding box in the msh file.
!
! Returns:
!   ans : REAL(DFP) - the smallest x coordinate
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getMaxX]], [[ent_getMinY]]

INTERFACE
  MODULE PURE FUNCTION ent_getMinX(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the smallest x coordinate
  END FUNCTION ent_getMinX
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getMinY
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the smallest y coordinate of an entity
!
! Returns `obj%minY`.
! This is the lower y bound of the entity bounding box in the msh file.
!
! Returns:
!   ans : REAL(DFP) - the smallest y coordinate
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getMinX]], [[ent_getMinZ]]

INTERFACE
  MODULE PURE FUNCTION ent_getMinY(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the smallest y coordinate
  END FUNCTION ent_getMinY
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getMinZ
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the smallest z coordinate of an entity
!
! Returns `obj%minZ`.
! This is the lower z bound of the entity bounding box in the msh file.
!
! Returns:
!   ans : REAL(DFP) - the smallest z coordinate
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getMinY]], [[ent_getMaxX]]

INTERFACE
  MODULE PURE FUNCTION ent_getMinZ(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the smallest z coordinate
  END FUNCTION ent_getMinZ
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getMaxX
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the largest x coordinate of an entity
!
! Returns `obj%maxX`.
! This is the upper x bound of the entity bounding box in the msh file.
!
! Returns:
!   ans : REAL(DFP) - the largest x coordinate
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getMinX]]

INTERFACE
  MODULE PURE FUNCTION ent_getMaxX(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the largest x coordinate
  END FUNCTION ent_getMaxX
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getMaxY
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the largest y coordinate of an entity
!
! Returns `obj%maxY`.
! This is the upper y bound of the entity bounding box in the msh file.
!
! Returns:
!   ans : REAL(DFP) - the largest y coordinate
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getMaxX]], [[ent_getMaxZ]]

INTERFACE
  MODULE PURE FUNCTION ent_getMaxY(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the largest y coordinate
  END FUNCTION ent_getMaxY
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getMaxZ
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the largest z coordinate of an entity
!
! Returns `obj%maxZ`.
! This is the upper z bound of the entity bounding box in the msh file.
!
! Returns:
!   ans : REAL(DFP) - the largest z coordinate
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getMaxX]], [[ent_getMaxY]]

INTERFACE
  MODULE PURE FUNCTION ent_getMaxZ(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the largest z coordinate
  END FUNCTION ent_getMaxZ
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getX
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the x coordinate of a point entity
!
! Returns `obj%x`.
! A point entity sets this value.
! For other entities it keeps its default, `0.0`.
!
! Returns:
!   ans : REAL(DFP) - the x coordinate of the point
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getY]], [[ent_getZ]]

INTERFACE
  MODULE PURE FUNCTION ent_getX(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the x coordinate of the point
  END FUNCTION ent_getX
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getY
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the y coordinate of a point entity
!
! Returns `obj%y`.
! A point entity sets this value.
! For other entities it keeps its default, `0.0`.
!
! Returns:
!   ans : REAL(DFP) - the y coordinate of the point
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getX]], [[ent_getZ]]

INTERFACE
  MODULE PURE FUNCTION ent_getY(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the y coordinate of the point
  END FUNCTION ent_getY
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   getZ
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the z coordinate of a point entity
!
! Returns `obj%z`.
! A point entity sets this value.
! For other entities it keeps its default, `0.0`.
!
! Returns:
!   ans : REAL(DFP) - the z coordinate of the point
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)
!
! See also: [[ent_getX]], [[ent_getY]]

INTERFACE
  MODULE PURE FUNCTION ent_getZ(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP) :: ans
    !! the z coordinate of the point
  END FUNCTION ent_getZ
END INTERFACE

!----------------------------------------------------------------------------
!                                                              getNodeCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the nodal coordinates of an entity
!
! Returns a copy of `obj%nodeCoord`.
! Each column holds the coordinates of one node.
! If the entity has no coordinates, it returns an array of size `0 x 0`.
!
! Returns:
!   ans : REAL(DFP) - nodal coordinates, one column per node
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntitySetNodeCoord_test_1.F90)
!
! See also: [[ent_setNodeCoord]]

INTERFACE
  MODULE PURE FUNCTION ent_getNodeCoord(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    REAL(DFP), ALLOCATABLE :: Ans(:, :)
    !! nodal coordinates, one column per node
  END FUNCTION ent_getNodeCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                          getIntNodeNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the node numbers of an entity
!
! Returns a copy of `obj%intNodeNumber`.
! If the entity has no node numbers, it returns an empty array.
!
! Returns:
!   ans : INTEGER(I4B) - node numbers of the entity
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetIntNodeNumber_test_1.F90)
!
! See also: [[ent_setIntNodeNumber]]

INTERFACE
  MODULE PURE FUNCTION ent_getIntNodeNumber(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! node numbers of the entity
  END FUNCTION ent_getIntNodeNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                              getElemNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the element numbers of an entity
!
! Returns a copy of `obj%elemNumber`.
! If the entity has no element numbers, it returns an empty array.
!
! Returns:
!   ans : INTEGER(I4B) - element numbers of the entity
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetElemNumber_test_1.F90)
!
! See also: [[ent_setElemNumber]]

INTERFACE
  MODULE PURE FUNCTION ent_getElemNumber(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! element numbers of the entity
  END FUNCTION ent_getElemNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                         getBoundingEntity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the tags of the bounding entities
!
! Returns a copy of `obj%boundingEntity`.
! For example, the bounding entities of a surface are its curves.
! If the entity has none, it returns an empty array.
!
! Returns:
!   ans : INTEGER(I4B) - tags of the bounding entities
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshEntityRead_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION ent_getBoundingEntity(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! tags of the bounding entities
  END FUNCTION ent_getBoundingEntity
END INTERFACE

!----------------------------------------------------------------------------
!                                                            getConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the connectivity of one element of an entity
!
! Returns column `elemNum` of `obj%connectivity`.
! This is the list of node numbers of that element.
!
! @note
! `elemNum` is the position of the element in the entity, not the
! element number. It must lie in `1` to `SIZE(obj%connectivity, 2)`.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - node numbers of the element
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetConnectivity_test_1.F90)
!
! See also: [[ent_getConnectivity_b]]

INTERFACE
  MODULE PURE FUNCTION ent_getConnectivity_a(obj, elemNum) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B), INTENT(IN) :: elemNum
    !! position of the element, from 1 to `SIZE(obj%connectivity, 2)`
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! node numbers of the element
  END FUNCTION ent_getConnectivity_a
END INTERFACE

!----------------------------------------------------------------------------
!                                                            getConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the connectivity of all elements of an entity
!
! Returns a copy of `obj%connectivity`.
! Column `j` holds the node numbers of the `j`-th element.
! If the entity has no connectivity, it returns an array of size `0` by `0`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/SetConnectivity_test_1.F90)
!
! See also: [[ent_getConnectivity_a]]

INTERFACE
  MODULE PURE FUNCTION ent_getConnectivity_b(obj) RESULT(Ans)
    CLASS(mshEntity_), INTENT(IN) :: obj
    !! the entity
    INTEGER(I4B), ALLOCATABLE :: Ans(:, :)
    !! node numbers of all elements, one column per element
  END FUNCTION ent_getConnectivity_b
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE mshEntity_Class
