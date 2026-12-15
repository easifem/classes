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
! summary:         This module defines a class to handle elements in mesh file

MODULE mshElements_Class
USE BaseType
USE GlobalData
USE mshFormat_Class
USE TxtFile_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "mshElements_Class"

!----------------------------------------------------------------------------
!                                                              mshElements_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Holds the element summary of a Gmsh mesh file
!
! This class stores the header of the `$Elements` section of a Gmsh
! `.msh` file. It keeps the element count and the range of element tags.
! It does not store the elements themselves.
!
! For format version 2, the header holds `numElements` and nothing else.
! Reading such a file resets the other components to their defaults.
!
! The components are:
!
! - `numElements` is the total number of elements.
! - `numEntityBlocks` is the number of entity blocks.
! - `minElementTag` and `maxElementTag` bound the element tags.
!
! Changes:
!   - 2026-12-15: Removed the component `isSparse`, which had no use

TYPE :: mshElements_
  PRIVATE
  INTEGER(I4B) :: numElements = 0
  !! total number of elements in the file
  INTEGER(I4B) :: numEntityBlocks = 0
  !! number of entity blocks, set from the file for version 3 and later
  INTEGER(I4B) :: minElementTag = 0
  !! smallest element tag, set from the file for version 3 and later
  INTEGER(I4B) :: maxElementTag = 0
  !! largest element tag, set from the file for version 3 and later
CONTAINS
  PRIVATE
  FINAL :: el_Final
  !! Finalizer
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => el_Deallocate
  !! resets all components to their defaults
  PROCEDURE, PUBLIC, PASS(obj) :: GotoTag => el_GotoTag
  !! moves the file to the `$Elements` line
  PROCEDURE, PUBLIC, PASS(obj) :: READ => el_Read
  !! reads the `$Elements` header from the file
  PROCEDURE, PUBLIC, PASS(obj) :: WRITE => el_Write
  !! writes the `$Elements` header to the file
  PROCEDURE, PUBLIC, PASS(obj) :: getNumElements => el_getNumElements
  !! returns the total number of elements
  PROCEDURE, PUBLIC, PASS(obj) :: getNumEntityBlocks => el_getNumEntityBlocks
  !! returns the number of entity blocks
  PROCEDURE, PUBLIC, PASS(Obj) :: getMinElementTag => el_getMinElementTag
  !! returns the smallest element tag
  PROCEDURE, PUBLIC, PASS(Obj) :: getMaxElementTag => el_getMaxElementTag
  !! returns the largest element tag
END TYPE mshElements_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

PUBLIC :: mshElements_
TYPE(mshElements_), PUBLIC, PARAMETER :: TypemshElements = mshElements_()

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE :: mshElementsPointer_
  CLASS(mshElements_), POINTER :: Ptr => NULL()
END TYPE mshElementsPointer_
PUBLIC :: mshElementsPointer_

!----------------------------------------------------------------------------
!                                                                 Final
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[mshElements_]]
!
! The compiler calls this routine when `obj` goes out of scope.
! It resets `obj` to its default state.
!
! See also: [[mshElements_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE el_Final(obj)
    TYPE(mshElements_), INTENT(INOUT) :: obj
    !! the object to finalize
  END SUBROUTINE el_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Resets a [[mshElements_]] object to its default state
!
! Sets the counts and the tags to zero.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE el_Deallocate(obj)
    CLASS(mshElements_), INTENT(INOUT) :: obj
    !! the object to reset
  END SUBROUTINE el_Deallocate
END INTERFACE

INTERFACE DEALLOCATE
  MODULE PROCEDURE el_Deallocate
END INTERFACE DEALLOCATE

PUBLIC :: DEALLOCATE

!----------------------------------------------------------------------------
!                                                                   GotoTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Moves a mesh file to the line after `$Elements`
!
! This routine searches `mshFile` for the line `$Elements`.
! Afterwards the next read on the file returns the line that follows it.
! Blanks before the tag and a carriage return after it have no effect.
!
! The search starts at the top of the file on non-Darwin systems.
! On Darwin, it starts at the current position. When it reaches the end,
! it closes the file, reopens it and continues.
!
! If `mshFile` is not open or not readable, `error` returns `-1`.
! If the line is not found, `error` returns `-2`.
! Otherwise `error` returns `0`.
!
! Changes:
!   - 2026-12-15: Accepts leading blanks and CRLF line ends
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_GotoTag_test_1.F90)
! - [test 2](|classes|MSHFile/examples/el_GotoTag_test_2.F90)
!   with leading blanks and CRLF line ends
!
! See also: [[mshElements_:READ]]

INTERFACE
  MODULE SUBROUTINE el_GotoTag(obj, mshFile, error)
    CLASS(mshElements_), INTENT(IN) :: obj
    !! the elements object, not changed
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the mesh file, opened for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, -1 if the file is not readable, -2 if not found
  END SUBROUTINE el_GotoTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Reads the `$Elements` header from a mesh file
!
! This routine resets `obj` to its default state.
! Then it finds the `$Elements` line in `mshFile` and reads the line that
! follows it.
!
! For major version 3 or later, the line holds four numbers. These are
! the number of entity blocks, the number of elements, the smallest
! element tag and the largest element tag.
!
! For older versions, the line holds the number of elements alone.
! The routine sets `numElements`. The other values are zero.
!
! @note
! If the line is not found, `error` is not zero. The routine still
! tries to read the next line, so check `error` before using `obj`.
! @endnote
!
! Changes:
!   - 2026-12-15: Resets `obj` before it reads the header
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_Read_test_1.F90)
! - [test 2](|classes|MSHFile/examples/el_Read_test_2.F90)
! - [test 3](|classes|MSHFile/examples/el_Read_test_3.F90)
!   with a version 2 file after a version 4 file
!
! See also: [[mshElements_:GotoTag]]

INTERFACE
  MODULE SUBROUTINE el_Read(obj, mshFile, mshFormat, error)
    CLASS(mshElements_), INTENT(INOUT) :: obj
    !! the elements object to fill
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the mesh file, opened for reading
    TYPE(mshFormat_), INTENT(INOUT) :: mshFormat
    !! the format of the file; its major version selects the layout
    INTEGER(I4B), INTENT(INOUT) :: error
    !! 0 on success, nonzero if the `$Elements` line was not found
  END SUBROUTINE el_Read
END INTERFACE

!----------------------------------------------------------------------------
!                                                      WriteToFile@mshElement
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Writes the `$Elements` header line to a file
!
! This routine writes one line to `afile`. The line holds four numbers
! separated by spaces. These are the number of entity blocks, the number
! of elements, the smallest element tag and the largest element tag.
!
! It does not write the `$Elements` line or the elements.
!
! Changes:
!   - 2026-12-15: The intent of `obj` is `IN`, it was `INOUT`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_Write_test_1.F90)
! - [test 2](|classes|MSHFile/examples/el_Write_test_2.F90)
!   with an `INTENT(IN)` object
!
! See also: [[mshElements_:READ]]

INTERFACE
  MODULE SUBROUTINE el_Write(obj, afile)
    CLASS(mshElements_), INTENT(IN) :: obj
    !! the elements object to write
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the file, opened for writing
  END SUBROUTINE el_Write
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Display@mshElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Prints the content of a [[mshElements_]] object
!
! This routine prints a table of the element count, the number of
! entity blocks and the tag range.
! If `Msg` is not empty, it prints `Msg` first.
!
! Changes:
!   - 2026-12-15: Prints values with more than 4 digits
!   - 2026-12-15: Does not print the row `isSparse`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_Display_test_1.F90)
! - [test 2](|classes|MSHFile/examples/el_Display_test_2.F90)
!   with more than 9999 elements
! - [test 3](|classes|MSHFile/examples/el_Display_test_3.F90)
!   with an empty `$Elements` section

INTERFACE
  MODULE SUBROUTINE el_display(obj, Msg, UnitNo)
    CLASS(mshElements_), INTENT(IN) :: obj
    !! the object to print
    CHARACTER(*), INTENT(IN) :: Msg
    !! a title printed above the table; may be empty
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: UnitNo
    !! the unit to print to; default is the standard output
  END SUBROUTINE el_display
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE el_display
END INTERFACE Display

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                  TotalElements@mshElements
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Returns the total number of elements
!
! The value is zero until a read sets it from a file.
!
! Returns:
!   ans : INTEGER(I4B) - total number of elements
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_getNumElements_test_1.F90)
!   also covers the other three getters

INTERFACE
  MODULE PURE FUNCTION el_getNumElements(obj) RESULT(ans)
    CLASS(mshElements_), INTENT(IN) :: obj
    !! the elements object
    INTEGER(I4B) :: ans
    !! total number of elements
  END FUNCTION el_getNumElements
END INTERFACE

!----------------------------------------------------------------------------
!                                                         getNumEntityBlocks
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Returns the number of entity blocks
!
! The value is zero after reading a file of format version 2, because its
! header does not have this value.
!
! Returns:
!   ans : INTEGER(I4B) - number of entity blocks
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_getNumElements_test_1.F90)
!   also covers the other three getters

INTERFACE
  MODULE PURE FUNCTION el_getNumEntityBlocks(obj) RESULT(Ans)
    CLASS(mshElements_), INTENT(IN) :: obj
    !! the elements object
    INTEGER(I4B) :: ans
    !! number of entity blocks
  END FUNCTION el_getNumEntityBlocks
END INTERFACE

!----------------------------------------------------------------------------
!                                                          getMinElementTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-12
! summary: Returns the smallest element tag
!
! The value is zero after reading a file of format version 2, because its
! header does not have this value.
!
! Returns:
!   ans : INTEGER(I4B) - smallest element tag
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_getNumElements_test_1.F90)
!   also covers the other three getters

INTERFACE
  MODULE PURE FUNCTION el_getMinElementTag(obj) RESULT(Ans)
    CLASS(mshElements_), INTENT(IN) :: obj
    !! the elements object
    INTEGER(I4B) :: ans
    !! smallest element tag
  END FUNCTION el_getMinElementTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                          getMaxElementTag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-12
! summary: Returns the largest element tag
!
! The value is zero after reading a file of format version 2, because its
! header does not have this value.
!
! Returns:
!   ans : INTEGER(I4B) - largest element tag
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/el_getNumElements_test_1.F90)
!   also covers the other three getters

INTERFACE
  MODULE PURE FUNCTION el_getMaxElementTag(obj) RESULT(Ans)
    CLASS(mshElements_), INTENT(IN) :: obj
    !! the elements object
    INTEGER(I4B) :: ans
    !! largest element tag
  END FUNCTION el_getMaxElementTag
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE mshElements_Class
