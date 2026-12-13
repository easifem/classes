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

MODULE PVDFile_Class
USE Globaldata
USE BaseType
USE String_Class, ONLY: String
USE XMLFile_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE

CHARACTER(*), PARAMETER :: modName = "PVDFile_Class"
INTEGER(I4B), PARAMETER, PUBLIC :: PVD_ASCII = 1
!! Data format code for ASCII data.
INTEGER(I4B), PARAMETER, PUBLIC :: PVD_BINARY = 2
!! Data format code for inline binary data.
INTEGER(I4B), PARAMETER, PUBLIC :: PVD_APPENDED = 3
!! Data format code for appended data.
INTEGER(I4B), PARAMETER, PUBLIC :: PVD_RAW_APPENDED = 3
!! Data format code for raw appended data. Same value as `PVD_APPENDED`.
INTEGER(I4B), PARAMETER, PUBLIC :: PVD_BINARY_APPENDED = 4
!! Data format code for base64 encoded appended data.
CHARACTER(*), PARAMETER, DIMENSION(3) :: dataFormatName = &
  & [ &
  & "ascii   ", &
  & "binary  ", &
  & "appended" &
  & ]
PUBLIC :: PVDFile_
PUBLIC :: PVDFilePointer_

!----------------------------------------------------------------------------
!                                                                   PVDFile_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes a PVD file, the XML index of a VTK time series.
!
! A PVD file lists the VTK data files of a simulation, one `DataSet`
! entry per time step. ParaView reads it to show the whole series.
!
! `PVDFile_` extends `XMLFile_`. It adds routines that write the PVD
! header, the `DataSet` entries and the closing tags.
!
! A typical use has these steps.
!
! 1. Call `InitiatePVDFile` to create the file and write its header.
! 2. Call `WriteDataSetTag` once for each time step.
! 3. Call `Close` to write the closing tags and close the file.
!
! The type has two private components. `indent` is the number of spaces
! put before each tag. `attrNames` holds the attribute names of the
! `DataSet` tag.
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/InitiatePVDFile_test_1.F90)
! - [test 2](|classes|PVDFile/examples/WriteDataSetTag_test_1.F90)
!   with `WriteDataSetTag`
!
! See also: [[PVDFilePointer_]]

TYPE, EXTENDS(XMLFile_) :: PVDFile_
  PRIVATE
  ! INTEGER(I4B) :: dataFormat = 0
    !! `PVD_ASCII`
    !! `PVD_BINARY`
    !! `PVD_APPENDED`
    !! `PVD_RAW_APPENDED`
    !! `PVD_BINARY_APPENDED`
  INTEGER(I4B) :: indent = 0
    !! Number of spaces written before each tag.
    !! The write routines change it as they open and close tags.
  TYPE(String), DIMENSION(4) :: attrNames
    !! Attribute names of the `DataSet` tag: `part`, `group`,
    !! `timestep` and `file`. `InitiatePVDFile` sets them.
  ! LOGICAL(LGT) :: search = .FALSE.
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiatePVDFile
    !! Creates the file and writes its header.
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
    !! Resets the object and closes or deletes the file.
  FINAL :: obj_Final
    !! Calls `Deallocate` when the object goes out of scope.
  PROCEDURE, PUBLIC, PASS(obj) :: CLOSE => obj_Close
    !! Writes the closing tags and closes the file.

  ! IO:
  ! @TagsMethods
  PROCEDURE, PUBLIC, PASS(obj) :: WriteRootTag => obj_WriteRootTag
    !! Writes the XML declaration and the root tags.
  PROCEDURE, PUBLIC, PASS(obj) :: WriteDataSetTag => obj_WriteDataSetTag
    !! Writes a `DataSet` entry for one time step.
  PROCEDURE, PUBLIC, PASS(obj) :: WriteStartTag => obj_WriteStartTag
    !! Writes a start tag on its own line.
  PROCEDURE, PUBLIC, PASS(obj) :: WriteEndTag => obj_WriteEndTag
    !! Writes an end tag on its own line.
  PROCEDURE, PUBLIC, PASS(obj) :: WriteSelfClosingTag => &
    & obj_WriteSelfClosingTag
    !! Writes a self-closing tag on its own line.
  PROCEDURE, PUBLIC, PASS(obj) :: WriteTag => obj_WriteTag
    !! Writes a start tag, its content and the end tag.

END TYPE PVDFile_

!----------------------------------------------------------------------------
!                                                           PVDFilePointer_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-13
! summary: Holds a pointer to a `PVDFile_` object.
!
! Use this type to build arrays of pointers to PVD file objects.

TYPE :: PVDFilePointer_
  CLASS(PVDFile_), POINTER :: ptr => NULL()
    !! Pointer to the PVD file object. It is null by default.
END TYPE PVDFilePointer_

!----------------------------------------------------------------------------
!                                                PVDFile@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Creates a PVD file and writes its header.
!
! This routine creates and opens the file `filename`. It then writes the
! XML declaration, the `VTKFile` root tag and the `Collection` tag.
! After this, call `WriteDataSetTag` to add one entry per time step.
! Call `Close` to write the end tags and close the file.
!
! If the object is already initiated, the routine raises an error and
! returns. Call `Deallocate` first in that case.
!
! @note
! The routine writes a little-endian header.
! On a big-endian machine, it raises an error.
! @endnote
!
! @note
! The argument `dataFormat` is not used.
! @endnote
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/InitiatePVDFile_test_1.F90)
!
! See also: [[obj_WriteRootTag]], [[obj_Close]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE InitiatePVDFile(obj, filename, mode, dataFormat)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the file to create
    CHARACTER(*), OPTIONAL, INTENT(IN) :: mode
    !! access mode of `XMLFile_`: `"NEW"`, `"WRITE"` or `"OVERWRITE"`;
    !! default is `"NEW"`. `"READ"` fails, because the routine writes.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dataFormat
    !! not used
  END SUBROUTINE InitiatePVDFile
END INTERFACE

!----------------------------------------------------------------------------
!                                         Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Resets the PVD file object and closes or deletes the file.
!
! This routine calls `Deallocate` of `XMLFile_`. It then resets the
! indent level and the attribute names of the `DataSet` tag.
!
! If the file is open and `delete` is not `.TRUE.`, the routine calls
! `Close`. This writes the end tags and closes the file.
!
! @warning
! If `delete` is `.TRUE.`, you lose the file.
! @endwarning
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Close]], [[xmlFile_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj, delete)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: delete
    !! if `.TRUE.`, the routine deletes the file; default `.FALSE.`
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Finalizer of `PVDFile_`.
!
! The compiler calls this routine when a `PVDFile_` object goes out of
! scope. It calls `Deallocate`, which keeps the file. If the file is
! still open, `Deallocate` writes the end tags and closes it.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Close@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes the closing tags and closes the PVD file.
!
! If the file is open, the routine does these steps.
!
! 1. It writes the end tag of `Collection`.
! 2. It writes the end tag of `VTKFile`.
! 3. It closes the file.
!
! If the file is not open, the routine does nothing.
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/Close_test_1.F90)
!
! See also: [[obj_WriteEndTag]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Close(obj)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
  END SUBROUTINE obj_Close
END INTERFACE

!----------------------------------------------------------------------------
!                                                   WriteRootTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes the XML declaration and the root tags of a PVD file.
!
! The routine writes these items.
!
! 1. The XML declaration.
! 2. The `VTKFile` start tag with type `Collection`.
! 3. The `Collection` start tag.
!
! After this call, the indent level is 4. `InitiatePVDFile` calls this
! routine for you.
!
! Initiate and open the file for writing before you call this routine.
! Otherwise it raises an error. It supports little-endian output.
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/WriteRootTag_test_1.F90)
!
! See also: [[InitiatePVDFile]], [[obj_Close]]

INTERFACE
  MODULE SUBROUTINE obj_WriteRootTag(obj)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
  END SUBROUTINE obj_WriteRootTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                WriteDataSetTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes a `DataSet` entry for one time step.
!
! The routine writes one self-closing `DataSet` tag. The tag has the
! attributes `part`, `group`, `timestep` and `file`.
! The routine adds the quotation marks around the values.
!
! Initiate and open the file for writing before you call this routine.
! Otherwise it raises an error.
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/WriteDataSetTag_test_1.F90)
!
! See also: [[obj_WriteSelfClosingTag]], [[InitiatePVDFile]]

INTERFACE
  MODULE SUBROUTINE obj_WriteDataSetTag(obj, currentTime, filename, part,  &
                                      & group)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
    REAL(DFP), INTENT(IN) :: currentTime
    !! time value of the data set, written as `timestep`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the data file, for example a VTU file
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: part
    !! part number; default 0
    CHARACTER(*), OPTIONAL, INTENT(IN) :: group
    !! group name; default is an empty string
  END SUBROUTINE obj_WriteDataSetTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                  WriteStartTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes a start tag on its own line.
!
! The routine writes the start tag at the current indent level. It then
! increases the indent level by 2.
!
! @note
! The routine writes the attribute values as given. Include the
! quotation marks in each value, for example `"1"`.
! @endnote
!
! @note
! `WriteEndTag` does not decrease the indent level.
! @endnote
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/WriteStartTag_test_1.F90)
!
! See also: [[obj_WriteEndTag]], [[obj_WriteTag]]

INTERFACE
  MODULE SUBROUTINE obj_WriteStartTag(obj, name, attrNames, attrValues)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
    TYPE(String), INTENT(IN) :: name
    !! name of the tag
    TYPE(String), OPTIONAL, INTENT(IN) :: attrNames(:)
    !! attribute names
    TYPE(String), OPTIONAL, INTENT(IN) :: attrValues(:)
    !! attribute values, `SIZE(attrValues) = SIZE(attrNames)`
  END SUBROUTINE obj_WriteStartTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                    WriteEndTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes an end tag on its own line.
!
! The routine writes the end tag at the current indent level.
!
! @note
! The routine does not change the indent level. Set the level to match
! the start tag before you call it.
! @endnote
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/WriteStartTag_test_1.F90)
!
! See also: [[obj_WriteStartTag]]

INTERFACE
  MODULE SUBROUTINE obj_WriteEndTag(obj, name)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
    TYPE(String), INTENT(IN) :: name
    !! name of the tag
  END SUBROUTINE obj_WriteEndTag
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteSelfClosingTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes a self-closing tag on its own line.
!
! The routine writes a tag such as `<Item id="7"/>` at the current
! indent level. It does not change the indent level.
!
! @note
! The routine writes the attribute values as given. Include the
! quotation marks in each value.
! @endnote
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/WriteSelfClosingTag_test_1.F90)
!
! See also: [[obj_WriteDataSetTag]], [[obj_WriteTag]]

INTERFACE
  MODULE SUBROUTINE obj_WriteSelfClosingTag(obj, name, attrNames, &
    & attrValues)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
    TYPE(String), INTENT(IN) :: name
    !! name of the tag
    TYPE(String), OPTIONAL, INTENT(IN) :: attrNames(:)
    !! attribute names
    TYPE(String), OPTIONAL, INTENT(IN) :: attrValues(:)
    !! attribute values, `SIZE(attrValues) = SIZE(attrNames)`
  END SUBROUTINE obj_WriteSelfClosingTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                       WriteTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2024-02-03
! summary: Writes a start tag, its content and the end tag.
!
! The routine writes the start tag, the content on its own line, and
! the end tag. It uses the current indent level and does not change it.
!
! @note
! The routine writes the attribute values as given. Include the
! quotation marks in each value.
! @endnote
!
! Examples
!
! - [test 1](|classes|PVDFile/examples/WriteTag_test_1.F90)
!
! See also: [[obj_WriteStartTag]], [[obj_WriteSelfClosingTag]]

INTERFACE
  MODULE SUBROUTINE obj_WriteTag(obj, name, attrNames, &
    & attrValues, content)
    CLASS(PVDFile_), INTENT(INOUT) :: obj
    !! the PVD file object
    TYPE(String), INTENT(IN) :: name
    !! name of the tag
    TYPE(String), OPTIONAL, INTENT(IN) :: attrNames(:)
    !! attribute names
    TYPE(String), OPTIONAL, INTENT(IN) :: attrValues(:)
    !! attribute values, `SIZE(attrValues) = SIZE(attrNames)`
    TYPE(String), OPTIONAL, INTENT(IN) :: content
    !! text between the start tag and the end tag
  END SUBROUTINE obj_WriteTag
END INTERFACE

END MODULE PVDFile_Class
