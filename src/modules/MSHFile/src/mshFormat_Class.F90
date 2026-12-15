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
! summary: Reads and stores the `$MeshFormat` section of a msh4 file.
!
! A Gmsh msh4 file starts with a `$MeshFormat` section.
! The type [[mshFormat_]] reads, stores and writes this section.
! The section looks like this.
!
! ```
! $MeshFormat
! 4.1 0 8
! $EndMeshFormat
! ```
!
! The line between the tags has three numbers.
!
! - `4.1` is the version, in the form `majorVersion.minorVersion`.
! - `0` is the file type. It is 0 for an ASCII file and 1 for a binary
!   file.
! - `8` is the data size in bytes.

MODULE mshFormat_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                                 mshFormat_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Stores the `$MeshFormat` section of a msh4 file.
!
! The object holds the version, the file type and the data size of a
! msh4 file.
! Call `READ` to fill it from a file.
! Before that, it describes an ASCII file of version 4.1 with data size 8.
!
! Changes:
!   - 2026-12-15: All defaults describe the format `4.1 0 8`
!   - 2026-12-15: Removed the unused component `isASCII`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Read_mshFormat_test_1.F90)
! - [test 2](|classes|MSHFile/examples/Write_mshFormat_test_2.F90)
!
! See also: [[mshFormat_:READ]], [[mshFormat_:WRITE]]

TYPE :: mshFormat_
  PRIVATE
  REAL(DFP) :: version = 4.1_DFP
  !! version of the file, for example 4.1; set by `READ`
  INTEGER(I4B) :: majorVersion = 4_I4B
  !! integer part of `version`; set by `READ`
  INTEGER(I4B) :: minorVersion = 1_I4B
  !! integer after the dot of the version; set by `READ`
  INTEGER(I4B) :: fileType = 0
  !! file type, 0 for ASCII and 1 for binary
  INTEGER(I4B) :: dataSize = 8
  !! size of a floating point number in bytes, for example 8
  CHARACTER(10) :: MeshFormat = "4.1 0 8"
  !! the format line as text, for example `4.1 0 8`
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(Obj) :: Display => fmt_Display
      !! Display the content
  PROCEDURE, PUBLIC, PASS(Obj) :: getVersion => fmt_getVersion
      !! Returns the version
  PROCEDURE, PUBLIC, PASS(Obj) :: getMajorVersion => fmt_getMajorVersion
      !! Returns the major version
  PROCEDURE, PUBLIC, PASS(Obj) :: getMinorVersion => fmt_getMinorVersion
      !! Returns the minor version
  PROCEDURE, PUBLIC, PASS(Obj) :: getFileType => fmt_getFileType
      !! Returns the file type
  PROCEDURE, PUBLIC, PASS(Obj) :: getDataSize => fmt_getDataSize
      !! Returns the Datasize
  PROCEDURE, PUBLIC, PASS(Obj) :: getMeshFormat => fmt_getMeshFormat
      !! Return the Mesh format
  PROCEDURE, PUBLIC, PASS(obj) :: READ => fmt_Read
      !! Read format from a file
  PROCEDURE, PUBLIC, PASS(obj) :: WRITE => fmt_Write
      !! Write content to a file
  PROCEDURE, PUBLIC, PASS(obj) :: GotoTag => fmt_GotoTag
      !! Goto a tag
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => fmt_Finalize
      !! Finalize
END TYPE mshFormat_

PUBLIC :: mshFormat_
TYPE(mshFormat_), PUBLIC, PARAMETER :: TypemshFormat = mshFormat_()

!----------------------------------------------------------------------------
!                                                           mshFormatPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holds a pointer to a [[mshFormat_]] object.
!
! Use this type to build arrays of pointers to [[mshFormat_]] objects.

TYPE :: mshFormatPointer_
  CLASS(mshFormat_), POINTER :: Ptr => NULL()
  !! pointer to the mesh format object
END TYPE mshFormatPointer_

PUBLIC :: mshFormatPointer_

!----------------------------------------------------------------------------
!                                                          Display@mshFormat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Prints the mesh format line of a [[mshFormat_]] object.
!
! Prints the mesh format string, for example `4.1 0 8`, on one line.
! If `Msg` is not empty, the routine prints it first on its own line.
! The output goes to the unit `UnitNo`.
! If `UnitNo` is absent, it goes to the standard output.
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Display_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:getMeshFormat]]

INTERFACE
  MODULE SUBROUTINE fmt_Display(obj, Msg, UnitNo)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    CHARACTER(*), INTENT(IN) :: Msg
    !! message printed before the format line, skipped if empty
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: UnitNo
    !! unit number of the output, default is the standard output
  END SUBROUTINE fmt_Display
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE fmt_Display
END INTERFACE Display

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                                 getVersion
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Returns the version of the msh format.
!
! Returns the version as a real number, for example `4.1`.
! A new object has the value `4.1` until `READ` sets it.
!
! Changes:
!   - 2026-12-15: A new object returns `4.1`, it was `0.0`
!
! Returns:
!   Ans : REAL(DFP) - version, as `majorVersion.minorVersion`
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetVersion_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:getMajorVersion]], [[mshFormat_:getMinorVersion]]

INTERFACE
  MODULE PURE FUNCTION fmt_getVersion(obj) RESULT(Ans)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    REAL(DFP) :: Ans
    !! version of the format
  END FUNCTION fmt_getVersion
END INTERFACE

!----------------------------------------------------------------------------
!                                                           getMajorVersion
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Returns the major version of the msh format.
!
! For version `4.1` the major version is `4`.
! A new object has the value `4` until `READ` sets it.
!
! Returns:
!   Ans : INTEGER(I4B) - major version
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetVersion_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:getVersion]], [[mshFormat_:getMinorVersion]]

INTERFACE
  MODULE PURE FUNCTION fmt_getMajorVersion(obj) RESULT(Ans)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    INTEGER(I4B) :: Ans
    !! major version
  END FUNCTION fmt_getMajorVersion
END INTERFACE

!----------------------------------------------------------------------------
!                                                           getMinorVersion
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Returns the minor version of the msh format.
!
! For version `4.1` the minor version is `1`.
! A new object has the value `1` until `READ` sets it.
!
! Returns:
!   Ans : INTEGER(I4B) - minor version
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetVersion_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:getVersion]], [[mshFormat_:getMajorVersion]]

INTERFACE
  MODULE PURE FUNCTION fmt_getMinorVersion(obj) RESULT(Ans)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    INTEGER(I4B) :: Ans
    !! minor version
  END FUNCTION fmt_getMinorVersion
END INTERFACE

!----------------------------------------------------------------------------
!                                                              getFileType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Returns the file type of the msh file.
!
! Gmsh uses `0` for an ASCII file and `1` for a binary file.
! A new object has the value `0` until `READ` sets it.
!
! Returns:
!   Ans : INTEGER(I4B) - file type
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetFileType_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:getDataSize]]

INTERFACE
  MODULE PURE FUNCTION fmt_getFileType(obj) RESULT(Ans)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    INTEGER(I4B) :: Ans
    !! file type, 0 for ASCII and 1 for binary
  END FUNCTION fmt_getFileType
END INTERFACE

!----------------------------------------------------------------------------
!                                                                getDataSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Returns the data size of the msh file in bytes.
!
! This is the size of a floating-point number in the file.
! Gmsh writes `8` for double precision.
! A new object has the value `8` until `READ` sets it.
!
! Changes:
!   - 2026-12-15: A new object returns `8`, it was `0`
!
! Returns:
!   Ans : INTEGER(I4B) - data size in bytes
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetFileType_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:getFileType]]

INTERFACE
  MODULE PURE FUNCTION fmt_getDataSize(obj) RESULT(Ans)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    INTEGER(I4B) :: Ans
    !! data size in bytes
  END FUNCTION fmt_getDataSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                             getMeshFormat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Returns the mesh format line as a string.
!
! The string holds the version, the file type and the data size,
! separated by spaces, for example `4.1 0 8`.
! A new object holds `4.1 0 8`.
!
! Returns:
!   Ans : CHARACTER(10) - the mesh format line
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GetFileType_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:Display]]

INTERFACE
  MODULE PURE FUNCTION fmt_getMeshFormat(obj) RESULT(Ans)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    CHARACTER(10) :: Ans
    !! the mesh format line
  END FUNCTION fmt_getMeshFormat
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadFromFile@mshFormat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Reads the `$MeshFormat` section of a msh file.
!
! The routine does the following.
!
! 1. It moves to the `$MeshFormat` tag in `mshFile`.
! 2. It reads the version, the file type and the data size.
! 3. It stores them, with the major and minor version and the format line.
!
! The minor version is the integer after the dot of the version.
! It is 1 for `4.1` and 0 if the version has no dot.
!
! If the tag is missing, `error` is not zero and `obj` keeps its old values.
! In debug builds, `GotoTag` also raises an error through the exception
! handler.
!
! @note
! `mshFile` must be open with read access.
! @endnote
!
! Changes:
!   - 2026-12-15: Raises no second error after `GotoTag` fails
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Read_mshFormat_test_1.F90)
!
! See also: [[mshFormat_:GotoTag]]

INTERFACE
  MODULE SUBROUTINE fmt_Read(obj, mshFile, error)
    CLASS(mshFormat_), INTENT(INOUT) :: obj
    !! the mesh format object
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, open for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! error code, 0 on success, nonzero if the tag is not found
  END SUBROUTINE fmt_Read
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Write@mshFormat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Writes the `$MeshFormat` section to a msh file.
!
! The routine writes three lines at the current position of `afile`.
!
! 1. `$MeshFormat`
! 2. the mesh format line, for example `4.1 0 8`
! 3. `$EndMeshFormat`
!
! If a write fails, debug builds raise an error through the exception
! handler. Release builds do not check this.
!
! @note
! `afile` must be open with write access.
! @endnote
!
! Changes:
!   - 2026-12-15: The intent of `obj` is `IN`, it was `INOUT`
!   - 2026-12-15: Release builds raise no error if a write fails
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Write_mshFormat_test_1.F90)
! - [test 2](|classes|MSHFile/examples/Write_mshFormat_test_2.F90)
! - [test 3](|classes|MSHFile/examples/Write_mshFormat_test_3.F90)
!
! See also: [[mshFormat_:READ]]

INTERFACE
  MODULE SUBROUTINE fmt_Write(obj, afile)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    CLASS(TxtFile_), INTENT(INOUT) :: afile
    !! the msh file, open for writing
  END SUBROUTINE fmt_Write
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GotoTag@mshFormat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Moves to the `$MeshFormat` tag in a msh file.
!
! The routine searches `mshFile` for the line `$MeshFormat`.
! On success, the next read on `mshFile` returns the line after the tag.
! Blanks before the tag and a carriage return after it have no effect.
!
! The `error` value tells what happened.
!
! - `0`: the routine found the tag.
! - `-1`: the file is not open, or it has no read access.
! - `-2`: the tag was not found, or a read failed.
!
! In each failure, debug builds also raise an error through the
! exception handler.
!
! Changes:
!   - 2026-12-15: Accepts leading blanks and CRLF line ends
!   - 2026-12-15: Release builds return `error` and raise no error
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/GotoTag_mshFormat_test_1.F90)
! - [test 2](|classes|MSHFile/examples/GotoTag_mshFormat_test_2.F90)
!
! See also: [[mshFormat_:READ]]

INTERFACE
  MODULE SUBROUTINE fmt_GotoTag(obj, mshFile, error)
    CLASS(mshFormat_), INTENT(IN) :: obj
    !! the mesh format object
    CLASS(TxtFile_), INTENT(INOUT) :: mshFile
    !! the msh file, open for reading
    INTEGER(I4B), INTENT(INOUT) :: error
    !! error code, see the description
  END SUBROUTINE fmt_GotoTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Deallocate@mshFormat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Resets a [[mshFormat_]] object to its default state.
!
! Sets every component of [[mshFormat_]] to the value of a new object.
! The version, the file type and the data size go back to their
! defaults. Call it to reuse `obj` for another file.
!
! `obj` can also be of a type that extends [[mshFormat_]].
! The routine keeps the components that the extended type adds.
!
! Changes:
!   - 2026-12-15: Also resets an object of an extended type
!
! Examples
!
! - [test 1](|classes|MSHFile/examples/Deallocate_mshFormat_test_1.F90)
! - [test 2](|classes|MSHFile/examples/Deallocate_mshFormat_test_2.F90)
!
! See also: [[mshFormat_:READ]]

INTERFACE
  MODULE SUBROUTINE fmt_Finalize(obj)
    CLASS(mshFormat_), INTENT(INOUT) :: obj
    !! the mesh format object, reset on exit
  END SUBROUTINE fmt_Finalize
END INTERFACE

INTERFACE DEALLOCATE
  MODULE PROCEDURE fmt_Finalize
END INTERFACE DEALLOCATE

PUBLIC :: DEALLOCATE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE mshFormat_Class
