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
! date:         11 June 2021
! summary:         This module implements a class for handling nodes in mesh file

MODULE mshNodes_Class
USE BaseType
USE GlobalData
USE mshFormat_Class
USE TxtFile_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "mshNodes_Class"

!----------------------------------------------------------------------------
!                                                                 mshNodes_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Stores the header of the `$Nodes` section of a gmsh mesh file.
!
! This type holds the summary data of the nodes in a mesh file.
! It does not store the coordinates of the nodes.
! Use [[mshNodes_:READ]] to fill it from a file.
! Use [[mshNodes_:DEALLOCATE]] to reset it.
!
! The components are private.
! Use the `getNumEntityBlocks`, `getNumNodes`, `getMaxNodeTag`,
! `getMinNodeTag` and `getIsSparse` bindings to read them.
!
! Changes:
!   - 2026-12-15: Added the binding `getIsSparse`

TYPE :: mshNodes_
  PRIVATE
  INTEGER(I4B) :: numNodes = 0
    !! total number of nodes
  INTEGER(I4B) :: numEntityBlocks = 0
    !! number of entity blocks that contain the nodes.
    !! It stays 0 for mesh files of major version 2 or lower.
  INTEGER(I4B) :: minNodeTag = 0
    !! smallest node tag.
    !! It stays 0 for mesh files of major version 2 or lower.
  INTEGER(I4B) :: maxNodeTag = 0
    !! largest node tag.
    !! It stays 0 for mesh files of major version 2 or lower.
  LOGICAL(LGT) :: isSparse = .FALSE.
    !! `.TRUE.` if the node tags have gaps, that is, if
    !! `maxNodeTag - minNodeTag` is not `numNodes - 1`.
    !! It is `.FALSE.` if there are no nodes.
    !! It stays `.FALSE.` for mesh files of major version 2 or lower.

CONTAINS
  FINAL :: n_Final
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => n_Deallocate
      !! Deallocate From the object
  PROCEDURE, PUBLIC, PASS(obj) :: GotoTag => n_GotoTag
      !! Go to the node tag in mesh file
  PROCEDURE, PUBLIC, PASS(obj) :: READ => n_Read
      !! read content from file
  PROCEDURE, PUBLIC, PASS(obj) :: WRITE => n_Write
      !! write data to file
  PROCEDURE, PUBLIC, PASS(obj) :: Display => n_Display
      !! Display the content of msh Nodes
  PROCEDURE, PUBLIC, PASS(obj) :: getNumEntityBlocks => n_getNumEntityBlocks
  PROCEDURE, PUBLIC, PASS(Obj) :: getNumNodes => n_getNumNodes
  PROCEDURE, PUBLIC, PASS(Obj) :: getMaxNodeTag => n_getMaxNodeTag
  PROCEDURE, PUBLIC, PASS(Obj) :: getMinNodeTag => n_getMinNodeTag
  PROCEDURE, PUBLIC, PASS(obj) :: getIsSparse => n_getIsSparse
      !! Returns true if the node tags have gaps
END TYPE mshNodes_

PUBLIC :: mshNodes_
TYPE(mshNodes_), PUBLIC, PARAMETER :: TypeMshNodes = mshNodes_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: mshNodesPointer_
  CLASS(mshNodes_), POINTER :: Ptr => NULL()
END TYPE mshNodesPointer_
PUBLIC :: mshNodesPointer_

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

INTERFACE
  MODULE SUBROUTINE n_Final(obj)
    TYPE(mshNodes_), INTENT(INOUT) :: obj
  END SUBROUTINE n_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Resets an [[mshNodes_]] object to its empty state.
!
! This sets all counts and tags to 0 and `isSparse` to `.FALSE.`.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE n_Deallocate(obj)
    CLASS(mshNodes_), INTENT(INOUT) :: obj
    !! the nodes object to reset
  END SUBROUTINE n_Deallocate
END INTERFACE

INTERFACE DEALLOCATE
  MODULE PROCEDURE n_Deallocate
END INTERFACE DEALLOCATE

PUBLIC :: DEALLOCATE

!----------------------------------------------------------------------------
!                                                                   GotoTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Moves the read position of a mesh file to the `$Nodes` section.
!
! This routine searches the file for the line `$Nodes`.
! The file is then positioned on the line after it.
! Blanks before the tag and a carriage return after it have no effect.
! If the search fails, it raises an error and sets `error` to a
! negative value.
!
! The search starts at the first line of the file.
! With `Darwin_SYSTEM` defined, it starts at the current position.
! At the end of the file it closes and reopens the file, and goes on
! from the first line once.
!
! The routine returns these values in `error`.
!
! - 0 means it found the tag.
! - -1 means the file is not open or has no read access.
! - -2 means it did not find the tag.
!
! Changes:
!   - 2026-12-15: Accepts leading blanks and CRLF line ends
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_GotoTag_test_1.F90)
! - [test 2](|classes|MSHFile/examples/el_GotoTag_test_2.F90)
!   with leading blanks and CRLF line ends

INTERFACE
  MODULE SUBROUTINE n_GotoTag(obj, mshFile, error)
    CLASS(mshNodes_), INTENT(IN) :: obj
    !! the nodes object
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the mesh file, it must be open with read access
    INTEGER(I4B), INTENT(INOUT) :: error
    !! error code: 0 on success, -1 or -2 on failure
  END SUBROUTINE n_GotoTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Reads the header of the `$Nodes` section from a mesh file.
!
! This routine does the following.
!
! 1. It resets `obj` with [[mshNodes_:DEALLOCATE]].
! 2. It moves to the `$Nodes` line with [[mshNodes_:GotoTag]].
! 3. For major version 3 or higher, it reads four values. They are the
!    number of entity blocks, the number of nodes, and the smallest and
!    largest node tags. It also sets `isSparse`.
! 4. For lower major versions, it reads the number of nodes. The
!    other counts and tags are 0, and `isSparse` is `.FALSE.`.
!
! The routine reads the header line and nothing else.
! It does not read the node coordinates.
!
! @note
! If GotoTag fails, the routine raises an error but still reads the
! header. With `e%SetStopOnError(.FALSE.)` this read can fail at the
! end of the file and stop the program.
! @endnote
!
! Changes:
!   - 2026-12-15: Resets `obj` before it reads the header
!   - 2026-12-15: `isSparse` is `.FALSE.` for a section without nodes
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Read_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshNodes_Read_test_2.F90)
! - [test 3](|classes|MSHFile/examples/mshNodes_Read_test_3.F90)
!   with a version 2 file after a version 4 file
!
! See also: [[mshNodes_:GotoTag]]

INTERFACE
  MODULE SUBROUTINE n_Read(obj, mshFile, mshFormat, error)
    CLASS(mshNodes_), INTENT(INOUT) :: obj
    !! the nodes object to fill
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the mesh file, it must be open with read access
    TYPE(mshFormat_), INTENT(INOUT) :: mshFormat
    !! the format of the mesh file, it gives the major version
    INTEGER(I4B), INTENT(INOUT) :: error
    !! error code from the search for `$Nodes`, 0 on success
  END SUBROUTINE n_Read
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Writes the header line of the nodes section to a file.
!
! This routine writes one line with four integers separated by blanks.
! They are the number of entity blocks, the number of nodes, the
! smallest node tag and the largest node tag.
! It does not write the `$Nodes` tag or the node coordinates.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Write_test_1.F90)

INTERFACE
  MODULE SUBROUTINE n_Write(obj, afile)
    CLASS(mshNodes_), INTENT(INOUT) :: obj
    !! the nodes object to write
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the file to write to, it must be open with write access
  END SUBROUTINE n_Write
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Prints the contents of an [[mshNodes_]] object as a table.
!
! The table lists the number of nodes, the number of entity blocks,
! the smallest and largest node tags, and `isSparse`.
! If `Msg` is not empty, the routine prints it first.
! The output goes to the unit `UnitNo`, or to standard output if
! `UnitNo` is absent.
!
! Changes:
!   - 2026-12-15: Prints values with more than 4 digits
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Display_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshNodes_Display_test_2.F90)
!   with more than 9999 nodes

INTERFACE
  MODULE SUBROUTINE n_Display(obj, Msg, UnitNo)
    CLASS(mshNodes_), INTENT(IN) :: obj
    !! the nodes object
    CHARACTER(*), INTENT(IN) :: Msg
    !! message printed above the table
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: UnitNo
    !! unit number of the output, default is standard output
  END SUBROUTINE n_Display
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE n_display
END INTERFACE Display

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                         getNumEntityBlocks
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Returns the number of entity blocks that contain the nodes.
!
! The value is 0 until [[mshNodes_:READ]] has read a mesh file of
! major version 3 or higher.
!
! Returns:
!   ans : INTEGER(I4B) - number of entity blocks
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Read_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshNodes_Read_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION n_getNumEntityBlocks(obj) RESULT(Ans)
    CLASS(mshNodes_), INTENT(IN) :: obj
    !! the nodes object
    INTEGER(I4B) :: ans
    !! number of entity blocks
  END FUNCTION n_getNumEntityBlocks
END INTERFACE

!----------------------------------------------------------------------------
!                                                         getNumNodes
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Returns the total number of nodes.
!
! The value is 0 until [[mshNodes_:READ]] has read a mesh file.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Read_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshNodes_Read_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION n_getNumNodes(obj) RESULT(Ans)
    CLASS(mshNodes_), INTENT(IN) :: obj
    !! the nodes object
    INTEGER(I4B) :: ans
    !! number of nodes
  END FUNCTION n_getNumNodes
END INTERFACE

!----------------------------------------------------------------------------
!                                                            getMaxNodeTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the largest node tag.
!
! The value is 0 until [[mshNodes_:READ]] has read a mesh file of
! major version 3 or higher.
!
! Returns:
!   ans : INTEGER(I4B) - largest node tag
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Read_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshNodes_Read_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION n_getMaxNodeTag(obj) RESULT(Ans)
    CLASS(mshNodes_), INTENT(IN) :: obj
    !! the nodes object
    INTEGER(I4B) :: ans
    !! largest node tag
  END FUNCTION n_getMaxNodeTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                            getMinNodeTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the smallest node tag.
!
! The value is 0 until [[mshNodes_:READ]] has read a mesh file of
! major version 3 or higher.
!
! Returns:
!   ans : INTEGER(I4B) - smallest node tag
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_Read_test_1.F90)
! - [test 2](|classes|MSHFile/examples/mshNodes_Read_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION n_getMinNodeTag(obj) RESULT(Ans)
    CLASS(mshNodes_), INTENT(IN) :: obj
    !! the nodes object
    INTEGER(I4B) :: ans
    !! smallest node tag
  END FUNCTION n_getMinNodeTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                               getIsSparse
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Returns true if the node tags have gaps.
!
! The tags have gaps if `maxNodeTag - minNodeTag` is not `numNodes - 1`.
! An array with the size `maxNodeTag` then has unused entries.
!
! The value is `.FALSE.` for a section without nodes. It is also
! `.FALSE.` for a mesh file of major version 2 or lower, because its
! header has no tags.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the node tags have gaps
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/mshNodes_GetIsSparse_test_1.F90)
!
! See also: [[mshNodes_:getMinNodeTag]], [[mshNodes_:getMaxNodeTag]]

INTERFACE
  MODULE PURE FUNCTION n_getIsSparse(obj) RESULT(ans)
    CLASS(mshNodes_), INTENT(IN) :: obj
    !! the nodes object
    LOGICAL(LGT) :: ans
    !! true if the node tags have gaps
  END FUNCTION n_getIsSparse
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------
END MODULE mshNodes_Class
