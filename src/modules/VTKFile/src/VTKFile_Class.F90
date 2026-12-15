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

MODULE VTKFile_Class
USE Globaldata, ONLY: I4B, LGT, DFP, INT8, INT16, INT32, INT64, &
  REAL32, REAL64, endianL, CHAR_LF, &
  CHAR_SPACE, endian, BYInt16, BYInt8, &
  ByReal32, ByReal64, BYInt32, BYInt64
USE String_Class, ONLY: String
USE XMLFile_Class, ONLY: XMLFile_, XMLTag_
USE ExceptionHandler_Class, ONLY: e
USE VTKDataArrayEncoder, ONLY: EncodeVTKDataArray

IMPLICIT NONE

PRIVATE

PUBLIC :: EncodeVTKdataArray

CHARACTER(*), PARAMETER :: modName = "VTKFile_Class"
INTEGER(I4B), PARAMETER :: MAX_LEN_DATA_STRUCTURENAME = 256
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_IMAGEDATA = 1
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_RECTILINEARGRID = 2
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_STRUCTUREDGRID = 3
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_POLYDATA = 4
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_UNSTRUCTUREDGRID = 5
INTEGER(I4B), PARAMETER, PUBLIC :: PARALLEL_VTK_IMAGEDATA = 6
INTEGER(I4B), PARAMETER, PUBLIC :: PARALLEL_VTK_RECTILINEARGRID = 7
INTEGER(I4B), PARAMETER, PUBLIC :: PARALLEL_VTK_STRUCTUREDGRID = 8
INTEGER(I4B), PARAMETER, PUBLIC :: PARALLEL_VTK_POLYDATA = 9
INTEGER(I4B), PARAMETER, PUBLIC :: PARALLEL_VTK_UNSTRUCTUREDGRID = 10
CHARACTER(*), PARAMETER, DIMENSION(10) :: DataStructureName = &
  [ &
    "ImageData        ", &
    "RectilinearGrid  ", &
    "StructuredGrid   ", &
    "PolyData         ", &
    "UnstructuredGrid ", &
    "PImageData       ", &
    "PRectilinearGrid ", &
    "PStructuredGrid  ", &
    "PPolyData        ", &
    "PUnstructuredGrid" &
    ]
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_ASCII = 1
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_BINARY = 2
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_APPENDED = 3
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_RAW_APPENDED = 3
INTEGER(I4B), PARAMETER, PUBLIC :: VTK_BINARY_APPENDED = 4
CHARACTER(*), PARAMETER, DIMENSION(3) :: &
  dataFormatName = ["ascii   ", "binary  ", "appended"]

PUBLIC :: VTKFile_
PUBLIC :: VTKFilePointer_

!----------------------------------------------------------------------------
!                                                                   VTKFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: Writes VTK XML files for structured and unstructured data.
!
! `VTKFile_` extends `XMLFile_`. It writes the XML formats of the
! Visualization Toolkit (VTK), such as `.vtu` and `.vtp` files.
!
! The components hold the state of the writer. Do not set them directly.
! Call `InitiateVTKFile` to set them. Call `Deallocate` to reset them.
!
! A file has one data structure type. It is one of ten constants, from
! `VTK_ImageData` to `PARALLEL_VTK_UnstructuredGrid`. It decides which
! tags the writer produces.
!
! A file has one data format. It decides where the values of the data
! arrays go. See the components `dataFormat` and `encoding4Appended`.
!
! See also: [[InitiateVTKFile]]

TYPE, EXTENDS(XMLFile_) :: VTKFile_
  PRIVATE
  LOGICAL(LGT) :: isStructured = .FALSE.
  !! True for a structured data set: image data, rectilinear grids,
  !! structured grids, and their parallel forms.
  INTEGER(I4B) :: dataStructureType = 0
  !! The data structure type, one of the following constants.
  !! 1 : `VTK_ImageData`
  !! 2 : `VTK_RectilinearGrid`
  !! 3 : `VTK_StructuredGrid`
  !! 4 : `VTK_PolyData`
  !! 5 : `VTK_UnstructuredGrid`
  !! 6 : `PARALLEL_VTK_ImageData`
  !! 7 : `PARALLEL_VTK_RectilinearGrid`
  !! 8 : `PARALLEL_VTK_StructuredGrid`
  !! 9 : `PARALLEL_VTK_PolyData`
  !! 10: `PARALLEL_VTK_UnstructuredGrid`
  CHARACTER(MAX_LEN_DATA_STRUCTURENAME) :: dataStructureName
  !! The VTK name of the data structure type.
  !! It is the type name without the `VTK_` prefix, for example
  !! `UnstructuredGrid`. Parallel types start with `P`, for example
  !! `PUnstructuredGrid`.
  INTEGER(I4B) :: dataFormat = 0
  !! The data format. After `InitiateVTKFile` it is `VTK_ASCII`,
  !! `VTK_BINARY` or `VTK_APPENDED`.
  !! `InitiateVTKFile` stores `VTK_BINARY_APPENDED` as `VTK_APPENDED`
  !! and sets `encoding4Appended` to "base64".
  !! `VTK_RAW_APPENDED` has the same value as `VTK_APPENDED`.
  INTEGER(I4B) :: wholeExtent(6) = 0
  !! The whole extent `[x1, x2, y1, y2, z1, z2]`.
  !! Structured data sets need it.
  REAL(DFP) :: origin(3) = 0.0_DFP
  !! The origin `x0, y0, z0`. Image data needs it.
  REAL(DFP) :: SPACING(3) = 1.0_DFP
  !! The grid spacing `dx, dy, dz`. Image data needs it.
  INTEGER(I4B) :: indent = 0
  !! The current indentation of the XML output, in spaces
  INTEGER(I4B) :: offset = 0
  !! The offset of the next data array in the appended data.
  !! The other formats do not use it.
  TYPE(String) :: encoding4Appended
  !! The encoding of the appended data, "raw" or "base64"
  INTEGER(I4B) :: scratch = 0
  !! The unit number of the scratch file for the appended data
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateVTKFile
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => VTKFile_Deallocate
  FINAL :: VTKFile_Final
  PROCEDURE, PUBLIC, PASS(obj) :: CLOSE => VTKFile_Close
  PROCEDURE, PASS(obj) :: UpdateOffset => VTKFile_UpdateOffset
  PROCEDURE, PASS(obj) :: OpenScratchFile => VTKFile_OpenScratchFile
  PROCEDURE, PASS(obj) :: CloseScratchFile => VTKFile_CloseScratchFile

  ! IO:
  ! @TagsMethods
  PROCEDURE, PUBLIC, PASS(obj) :: WriteRootTag => VTKFile_WriteRootTag
  PROCEDURE, PUBLIC, PASS(obj) :: WriteDataStructureTag => &
    VTKFile_WriteDataStructureTag
  PROCEDURE, PUBLIC, PASS(obj) :: WriteStartTag => VTKFile_WriteStartTag
  PROCEDURE, PUBLIC, PASS(obj) :: WriteEndTag => VTKFile_WriteEndTag
  PROCEDURE, PUBLIC, PASS(obj) :: WriteSelfClosingTag => &
    VTKFile_WriteSelfClosingTag
  PROCEDURE, PUBLIC, PASS(obj) :: WriteTag => VTKFile_WriteTag

  ! IO:
  ! @VertMethods
  PROCEDURE, PUBLIC, PASS(obj) :: WriteVerts => VTKFile_WriteVerts

  ! IO:
  ! @CellMethods
  PROCEDURE, PUBLIC, PASS(obj) :: WriteCells => VTKFile_WriteCells

  ! IO:
  ! @dataArrayMethods
  PROCEDURE, PUBLIC, PASS(obj) :: WriteDataArrayTag => &
    VTKFile_WriteDataArrayTag
  PROCEDURE, PUBLIC, PASS(obj) :: WriteDataArrayLocationTag => &
    VTKFile_WriteDataArrayLocationTag
  PROCEDURE, PASS(obj) :: &
    VTKFile_WriteDataArrayLocationTag, &
    VTKFile_WriteDataArray_Rank1_Real32, &
    VTKFile_WriteDataArray_Rank1_Real64, &
    VTKFile_WriteDataArray_Rank1_Int64, &
    VTKFile_WriteDataArray_Rank1_Int32, &
    VTKFile_WriteDataArray_Rank1_Int16, &
    VTKFile_WriteDataArray_Rank1_Int8, &
    VTKFile_WriteDataArray_Rank2_Real32, &
    VTKFile_WriteDataArray_Rank2_Real64, &
    VTKFile_WriteDataArray_Rank2_Int64, &
    VTKFile_WriteDataArray_Rank2_Int32, &
    VTKFile_WriteDataArray_Rank2_Int16, &
    VTKFile_WriteDataArray_Rank2_Int8, &
    VTKFile_WriteDataArray_Rank3_Real32, &
    VTKFile_WriteDataArray_Rank3_Real64, &
    VTKFile_WriteDataArray_Rank3_Int64, &
    VTKFile_WriteDataArray_Rank3_Int32, &
    VTKFile_WriteDataArray_Rank3_Int16, &
    VTKFile_WriteDataArray_Rank3_Int8, &
    VTKFile_WriteDataArray_Rank4_Real32, &
    VTKFile_WriteDataArray_Rank4_Real64, &
    VTKFile_WriteDataArray_Rank4_Int64, &
    VTKFile_WriteDataArray_Rank4_Int32, &
    VTKFile_WriteDataArray_Rank4_Int16, &
    VTKFile_WriteDataArray_Rank4_Int8, &
    VTKFile_WriteDataArray_XYZ_Rank1_Real32, &
    VTKFile_WriteDataArray_XYZ_Rank1_Real64, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int64, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int32, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int16, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int8, &
    VTKFile_WriteDataArray_XYZ_Rank2_Real32, &
    VTKFile_WriteDataArray_XYZ_Rank2_Real64, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int64, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int32, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int16, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int8, &
    VTKFile_WriteDataArray_XYZ_Rank3_Real32, &
    VTKFile_WriteDataArray_XYZ_Rank3_Real64, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int64, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int32, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int16, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int8

  GENERIC, PUBLIC :: WriteDataArray => &
    VTKFile_WriteDataArrayLocationTag, &
    VTKFile_WriteDataArray_Rank1_Real32, &
    VTKFile_WriteDataArray_Rank1_Real64, &
    VTKFile_WriteDataArray_Rank1_Int64, &
    VTKFile_WriteDataArray_Rank1_Int32, &
    VTKFile_WriteDataArray_Rank1_Int16, &
    VTKFile_WriteDataArray_Rank1_Int8, &
    VTKFile_WriteDataArray_Rank2_Real32, &
    VTKFile_WriteDataArray_Rank2_Real64, &
    VTKFile_WriteDataArray_Rank2_Int64, &
    VTKFile_WriteDataArray_Rank2_Int32, &
    VTKFile_WriteDataArray_Rank2_Int16, &
    VTKFile_WriteDataArray_Rank2_Int8, &
    VTKFile_WriteDataArray_Rank3_Real32, &
    VTKFile_WriteDataArray_Rank3_Real64, &
    VTKFile_WriteDataArray_Rank3_Int64, &
    VTKFile_WriteDataArray_Rank3_Int32, &
    VTKFile_WriteDataArray_Rank3_Int16, &
    VTKFile_WriteDataArray_Rank3_Int8, &
    VTKFile_WriteDataArray_Rank4_Real32, &
    VTKFile_WriteDataArray_Rank4_Real64, &
    VTKFile_WriteDataArray_Rank4_Int64, &
    VTKFile_WriteDataArray_Rank4_Int32, &
    VTKFile_WriteDataArray_Rank4_Int16, &
    VTKFile_WriteDataArray_Rank4_Int8, &
    VTKFile_WriteDataArray_XYZ_Rank1_Real32, &
    VTKFile_WriteDataArray_XYZ_Rank1_Real64, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int64, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int32, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int16, &
    VTKFile_WriteDataArray_XYZ_Rank1_Int8, &
    VTKFile_WriteDataArray_XYZ_Rank2_Real32, &
    VTKFile_WriteDataArray_XYZ_Rank2_Real64, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int64, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int32, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int16, &
    VTKFile_WriteDataArray_XYZ_Rank2_Int8, &
    VTKFile_WriteDataArray_XYZ_Rank3_Real32, &
    VTKFile_WriteDataArray_XYZ_Rank3_Real64, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int64, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int32, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int16, &
    VTKFile_WriteDataArray_XYZ_Rank3_Int8

  ! IO:
  ! @dataArrayAppendedMethods
  PROCEDURE, PASS(obj) :: &
    VTKFile_WriteDataArray_Appended, &
    VTKFile_WriteToScratch1, &
    VTKFile_WriteToScratch2, &
    VTKFile_WriteToScratch3, &
    VTKFile_WriteToScratch4, &
    VTKFile_WriteToScratch5, &
    VTKFile_WriteToScratch6, &
    VTKFile_WriteToScratch7, &
    VTKFile_WriteToScratch8, &
    VTKFile_WriteToScratch9, &
    VTKFile_WriteToScratch10, &
    VTKFile_WriteToScratch11, &
    VTKFile_WriteToScratch12, &
    VTKFile_WriteToScratch13, &
    VTKFile_WriteToScratch14, &
    VTKFile_WriteToScratch15, &
    VTKFile_WriteToScratch16, &
    VTKFile_WriteToScratch17, &
    VTKFile_WriteToScratch18, &
    VTKFile_WriteToScratch19, &
    VTKFile_WriteToScratch20, &
    VTKFile_WriteToScratch21, &
    VTKFile_WriteToScratch22

  GENERIC, PUBLIC :: WriteDataArray => VTKFile_WriteDataArray_Appended

  GENERIC :: WriteToScratch => &
    VTKFile_WriteToScratch1, &
    VTKFile_WriteToScratch2, &
    VTKFile_WriteToScratch3, &
    VTKFile_WriteToScratch4, &
    VTKFile_WriteToScratch5, &
    VTKFile_WriteToScratch6, &
    VTKFile_WriteToScratch7, &
    VTKFile_WriteToScratch8, &
    VTKFile_WriteToScratch9, &
    VTKFile_WriteToScratch10, &
    VTKFile_WriteToScratch11, &
    VTKFile_WriteToScratch12, &
    VTKFile_WriteToScratch13, &
    VTKFile_WriteToScratch14, &
    VTKFile_WriteToScratch15, &
    VTKFile_WriteToScratch16, &
    VTKFile_WriteToScratch17, &
    VTKFile_WriteToScratch18, &
    VTKFile_WriteToScratch19, &
    VTKFile_WriteToScratch20, &
    VTKFile_WriteToScratch21, &
    VTKFile_WriteToScratch22

  ! IO:
  !@FielddataMethods
  GENERIC, PUBLIC :: WriteFielddata => VTKFile_WriteFielddata_1, &
    VTKFile_WriteFielddata_2

  PROCEDURE, PASS(obj) :: VTKFile_WriteFielddata_1, &
    VTKFile_WriteFielddata_2

  ! IO:
  ! @PointsMethods
  GENERIC, PUBLIC :: WritePoints => &
    VTKFile_WritePoints_1, &
    VTKFile_WritePoints_2, &
    VTKFile_WritePoints_3, &
    VTKFile_WritePoints_4, &
    VTKFile_WritePoints_5, &
    VTKFile_WritePoints_6

  PROCEDURE, PASS(obj) :: &
    VTKFile_WritePoints_1, &
    VTKFile_WritePoints_2, &
    VTKFile_WritePoints_3, &
    VTKFile_WritePoints_4, &
    VTKFile_WritePoints_5, &
    VTKFile_WritePoints_6

  ! IO:
  ! @PieceMethods
  GENERIC, PUBLIC :: WritePiece => &
    VTKFile_WritePiece_1, &
    VTKFile_WritePiece_2, &
    VTKFile_WritePiece_3, &
    VTKFile_WritePiece_4

  PROCEDURE, PASS(obj) :: &
    VTKFile_WritePiece_1, &
    VTKFile_WritePiece_2, &
    VTKFile_WritePiece_3, &
    VTKFile_WritePiece_4

  ! PROCEDURE, PUBLIC, PASS( obj ) :: WriteConnectivity
  ! PROCEDURE, PUBLIC, PASS( obj ) :: WriteGeo
END TYPE VTKFile_

!----------------------------------------------------------------------------
!                                                           VTKFilePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holds a pointer to a `VTKFile_` object.
!
! Use it to keep pointers to VTK files in an array.

TYPE :: VTKFilePointer_
  CLASS(VTKFile_), POINTER :: ptr => NULL()
  !! The pointer to the VTK file object
END TYPE VTKFilePointer_

!----------------------------------------------------------------------------
!                                                VTKFile@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Initiates a VTK file and writes its header tags.
!
! Creates a VTK file for writing.
! The routine does the following.
!
! 1. Stores the data format and the data structure type.
! 2. Initiates and opens the XML file.
! 3. Writes the root tag and the data structure tag.
! 4. Opens the scratch file for the appended data formats.
!
! The data format can be one of the following.
!
! - `VTK_ASCII`
! - `VTK_BINARY`
! - `VTK_APPENDED`: the appended data is in raw form. It is the same as
!   `VTK_RAW_APPENDED`.
! - `VTK_BINARY_APPENDED`: the appended data is in base64 form.
!
! The data structure type can be `VTK_ImageData`, `VTK_RectilinearGrid`,
! `VTK_StructuredGrid`, `VTK_PolyData` or `VTK_UnstructuredGrid`. The
! parallel types have the prefix `PARALLEL_`.
!
! @note
! For a structured data set, pass `WholeExtent`. A debug build raises an
! error when it is missing.
! @endnote
!
! Changes:
!   - 2026-12-15: removed the argument `isVolatile`, which never worked
!   - 2026-12-15: `SPACING` and `Origin` are real, they were integers
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/InitiateVTKFile_test_1.F90)
! - [test 2](|classes|VTKFile/examples/InitiateVTKFile_test_2.F90)
! - [test 3](|classes|VTKFile/examples/InitiateVTKFile_test_3.F90)

INTERFACE
  MODULE SUBROUTINE InitiateVTKFile(obj, filename, mode, dataFormat, &
                                    dataStructureType, WholeExtent, &
                                    meshdataFormat, SPACING, Origin)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: filename
    !! Name of the file
    CHARACTER(*), INTENT(IN), OPTIONAL :: mode
    !! File mode: "READ", "WRITE", "OVERWRITE" or "NEW".
    !! Default is "NEW".
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dataFormat
    !! Format of the data arrays: `VTK_ASCII`, `VTK_BINARY`,
    !! `VTK_APPENDED` or `VTK_BINARY_APPENDED`.
    !! Default is `VTK_BINARY_APPENDED`.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dataStructureType
    !! Type of the data set, for example `VTK_ImageData` or
    !! `VTK_StructuredGrid`.
    !! Default is `VTK_UnstructuredGrid`.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: WholeExtent(:)
    !! Extent [x1, x2, y1, y2, z1, z2].
    !! Needed for structured data sets.
    CHARACTER(*), INTENT(IN), OPTIONAL :: meshdataFormat
    !! Type of the mesh data, "Float32" or "Float64".
    !! Needed for the parallel types other than image data.
    REAL(DFP), INTENT(IN), OPTIONAL :: SPACING(:)
    !! Grid spacing [dx, dy, dz]. Used for image data.
    !! Default is 1 in each direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: Origin(:)
    !! Grid origin [x0, y0, z0]. Used for image data.
    !! Default is 0 in each direction.
  END SUBROUTINE InitiateVTKFile
END INTERFACE

!----------------------------------------------------------------------------
!                                         Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Resets the VTK file object and closes its file.
!
! Releases the XML file and resets all VTK settings to their defaults.
! After this call, you can initiate the object again.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE VTKFile_Deallocate(obj, delete)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: delete
    !! If true, the file is also deleted from the disk.
  END SUBROUTINE VTKFile_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Finalizer of the VTK file object.
!
! The compiler calls this routine when the object goes out of scope.
! It calls `Deallocate`.
!
! See also: [[VTKFile_Deallocate]]

INTERFACE
  MODULE SUBROUTINE VTKFile_Final(obj)
    TYPE(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
  END SUBROUTINE VTKFile_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                            UpdateOffset@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: Advances the offset of the appended data.
!
! Adds the size of one data array to the offset of the appended data.
! The size includes a header of one 32-bit integer.
! In base64 form, the routine counts the encoded size.
!
! This routine does nothing if the data format is not `VTK_APPENDED`.

INTERFACE
  MODULE ELEMENTAL SUBROUTINE VTKFile_UpdateOffset(obj, nByte)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(I4B), INTENT(IN) :: nByte
    !! Size of the data array in bytes
  END SUBROUTINE VTKFile_UpdateOffset
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Close@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Finishes the VTK file and closes it.
!
! If the file is open, the routine does the following.
!
! 1. Writes the end tag of the data structure.
! 2. Writes the appended data, if any.
! 3. Writes the end tag of `VTKFile`.
! 4. Closes the file.
! 5. Closes the scratch file.
!
! If the file is not open, the routine does nothing.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/Close_test_1.F90)

INTERFACE
  MODULE SUBROUTINE VTKFile_Close(obj)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
  END SUBROUTINE VTKFile_Close
END INTERFACE

!----------------------------------------------------------------------------
!                                         OpenScratchFile@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: Opens the scratch file for the appended data.
!
! The scratch file holds the data arrays until `Close` writes them to
! the VTK file. It is a temporary, unformatted stream file.
!
! This routine does nothing if the data format is not `VTK_APPENDED`.
! It raises an error if the open fails.

INTERFACE
  MODULE SUBROUTINE VTKFile_OpenScratchFile(obj)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
  END SUBROUTINE VTKFile_OpenScratchFile
END INTERFACE

!----------------------------------------------------------------------------
!                                       CloseScratchFile@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: Closes the scratch file.
!
! Closing deletes the scratch file.
!
! This routine does nothing if the data format is not `VTK_APPENDED`.
! It raises an error if the close fails.

INTERFACE
  MODULE SUBROUTINE VTKFile_CloseScratchFile(obj)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
  END SUBROUTINE VTKFile_CloseScratchFile
END INTERFACE

!----------------------------------------------------------------------------
!                                                   WriteRootTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: Writes the XML header and the root tag.
!
! Writes the XML declaration and the `VTKFile` start tag.
! The `type` attribute is the name of the data structure.
! The `byte_order` attribute is `LittleEndian` or `BigEndian`, as on the
! current machine. The routine sets the indent to 2.
!
! `InitiateVTKFile` calls this routine. You seldom need to call it.
!
! The output looks like this.
!
! ```xml
! <?xml version="1.0" encoding="UTF-8"?>
! <VTKFile type="UnstructuredGrid" version="1.0" byte_order="LittleEndian">
! ```
!
! The routine raises an error if the object is not initiated, not open,
! or not writable.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteRootTag_test_1.F90)
!
! See also: [[InitiateVTKFile]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteRootTag(obj)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
  END SUBROUTINE VTKFile_WriteRootTag
END INTERFACE

!----------------------------------------------------------------------------
!                                           WriteDataStructureTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-07
! summary: Writes the start tag of the data structure.
!
! Writes the start tag named after the data structure, for example
! `UnstructuredGrid`. The tag gets attributes that depend on the type.
!
! - `WholeExtent` for image data, rectilinear and structured grids.
! - `Origin` and `Spacing` for image data.
! - `GhostLevel` for all parallel types. Its value is 0, because the
!   class writes no ghost cells.
!
! The parallel types also get a child tag for the points. It is
! `PCoordinates` for rectilinear grids. It is `PPoints` for structured
! grids, unstructured grids and poly data. Both need `meshdataFormat`.
! Image data has no such tag.
!
! `InitiateVTKFile` calls this routine. You seldom need to call it.
!
! @note
! The routine raises an error and returns if `meshdataFormat` is missing
! for a parallel type other than image data.
! @endnote
!
! Changes:
!   - 2026-12-15: writes 0 for `GhostLevel`
!   - 2026-12-15: supports parallel image data and parallel poly data
!   - 2026-12-15: writes `WholeExtent` without padding blanks
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteDataStructureTag_test_1.F90)
! - [test 2](|classes|VTKFile/examples/WriteDataStructureTag_test_2.F90)
! - [test 3](|classes|VTKFile/examples/WriteDataStructureTag_test_3.F90)
!
! See also: [[InitiateVTKFile]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataStructureTag(obj, meshdataFormat)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    CHARACTER(*), INTENT(IN), OPTIONAL :: meshdataFormat
    !! Type of the mesh data, "Float32" or "Float64".
    !! Needed for the parallel types other than image data.
  END SUBROUTINE VTKFile_WriteDataStructureTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                  WriteStartTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Writes the start tag of an XML element.
!
! Writes the start tag at the current indent. Then it increases the
! indent by 2. Close the element later with `WriteEndTag`.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteStartTag_test_1.F90)
! - [test 2](|classes|VTKFile/examples/WriteStartTag_test_2.F90)
!   checks the indent
!
! See also: [[VTKFile_WriteEndTag]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteStartTag(obj, name, attrNames, attrValues)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the tag
    TYPE(String), INTENT(IN), OPTIONAL :: attrNames(:)
    !! Names of the attributes
    TYPE(String), INTENT(IN), OPTIONAL :: attrValues(:)
    !! Values of the attributes, in the order of `attrNames`.
    !! Give each value without quotes; the routine adds them.
  END SUBROUTINE VTKFile_WriteStartTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                    WriteEndTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Writes the end tag of an XML element.
!
! Decreases the indent by 2. Then it writes the end tag, which lines up
! with its start tag. Call it after the matching `WriteStartTag`.
!
! Changes:
!   - 2026-12-15: decreases the indent
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteStartTag_test_1.F90)
! - [test 2](|classes|VTKFile/examples/WriteStartTag_test_2.F90)
!   checks the indent
!
! See also: [[VTKFile_WriteStartTag]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteEndTag(obj, name)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the tag. It must match the start tag.
  END SUBROUTINE VTKFile_WriteEndTag
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteSelfClosingTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Writes a self-closing XML tag.
!
! Writes a tag that ends with `/>` at the current indent. The indent
! does not change.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteSelfClosingTag_test_1.F90)
!
! See also: [[VTKFile_WriteStartTag]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteSelfClosingTag(obj, name, attrNames, &
                                                attrValues)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the tag
    TYPE(String), INTENT(IN), OPTIONAL :: attrNames(:)
    !! Names of the attributes
    TYPE(String), INTENT(IN), OPTIONAL :: attrValues(:)
    !! Values of the attributes, in the order of `attrNames`.
    !! Give each value without quotes; the routine adds them.
  END SUBROUTINE VTKFile_WriteSelfClosingTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                       WriteTag@TagsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Writes a complete XML element with its content.
!
! Writes the start tag, the content and the end tag at the current
! indent. The content gets an extra indent. The indent does not change.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteTag_test_1.F90)
!
! See also: [[VTKFile_WriteStartTag]], [[VTKFile_WriteEndTag]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteTag(obj, name, attrNames, attrValues, &
                                     content)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the tag
    TYPE(String), INTENT(IN), OPTIONAL :: attrNames(:)
    !! Names of the attributes
    TYPE(String), INTENT(IN), OPTIONAL :: attrValues(:)
    !! Values of the attributes, in the order of `attrNames`.
    !! Give each value without quotes; the routine adds them.
    TYPE(String), INTENT(IN), OPTIONAL :: content
    !! Text between the start tag and the end tag
  END SUBROUTINE VTKFile_WriteTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                WriteVerts@WriteVertMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes the `Verts` element of a piece.
!
! Writes the `Verts` element. It holds two data arrays, in this order.
!
! 1. `connectivity`
! 2. `offsets`
!
! The routine uses `WriteDataArray`, so the data format of the file
! decides where the values go.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteVerts_test_1.F90)
!
! See also: [[VTKFile_WriteCells]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteVerts(obj, connectivity, offsets)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(I4B), INTENT(IN) :: connectivity(:)
    !! Node numbers of all vertex cells
    INTEGER(I4B), INTENT(IN) :: offsets(:)
    !! End position of each vertex cell in `connectivity`
  END SUBROUTINE VTKFile_WriteVerts
END INTERFACE

!----------------------------------------------------------------------------
!                                                WriteCells@CellMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes the `Cells` element of a piece.
!
! Writes the `Cells` element. It holds three data arrays, in this order.
!
! 1. `connectivity`
! 2. `offsets`
! 3. `types`
!
! The routine uses `WriteDataArray`, so the data format of the file
! decides where the values go.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteCells_test_1.F90)
!
! See also: [[VTKFile_WriteVerts]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteCells(obj, connectivity, offsets, types)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(I4B), INTENT(IN) :: connectivity(:)
    !! Node numbers of all cells, one cell after the other
    INTEGER(I4B), INTENT(IN) :: offsets(:)
    !! End position of each cell in `connectivity`
    INTEGER(INT8), INTENT(IN) :: types(:)
    !! VTK cell type of each cell
  END SUBROUTINE VTKFile_WriteCells
END INTERFACE

!----------------------------------------------------------------------------
!                                 WriteDataArrayLocationTag@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Opens or closes the `PointData` or `CellData` element.
!
! Writes the start or end tag that groups the data arrays of one
! location. The location is the node or the cell.
!
! - Location "NODE" gives `PointData`.
! - Location "CELL" gives `CellData`.
!
! For a parallel data structure, the tag name has the prefix `P`.
! Both arguments ignore the case of the text.
!
! @note
! Call this routine with "OPEN" before you write the data arrays of the
! location. Call it with "CLOSE" after the last array.
! @endnote
!
! @note
! One file can hold both node and cell data. Use one open and close pair
! for each location.
! @endnote
!
! Changes:
!   - 2026-12-15: adds the prefix for parallel image data and poly data
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteDataArrayLocationTag_test_1.F90)
! - [test 2](|classes|VTKFile/examples/WriteDataArrayLocationTag_test_2.F90)

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArrayLocationTag(obj, location, action)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: location
    !! "CELL" or "NODE"
    TYPE(String), INTENT(IN) :: action
    !! "OPEN" or "CLOSE"
  END SUBROUTINE VTKFile_WriteDataArrayLocationTag
END INTERFACE

!----------------------------------------------------------------------------
!                                         WriteDataArrayTag@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Writes a `DataArray` tag.
!
! Writes one `DataArray` element. The tag has the attributes `type`,
! `NumberOfComponents`, `Name` and `format`. The `format` attribute comes
! from the data format of the file.
!
! If `isTuples` is true, the tag also has the attribute `NumberOfTuples`,
! as the arrays of `FieldData` need. In this case the routine omits
! `NumberOfComponents` for data with one component, because VTK assumes
! one component by default.
!
! If `isOffset` is true, the routine writes a self-closing tag with an
! extra `offset` attribute. The value is the current offset of the
! appended data. Otherwise it writes the tag with `content` inside.
!
! The array writers `WriteDataArray` call this routine. They compute the
! number of tuples from the size of the data.
!
! Changes:
!   - 2026-12-15: adds `numberOfTuples`; `NumberOfTuples` had the number
!     of components as its value
!   - 2026-12-15: writes the numbers without padding blanks
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteDataArrayTag_test_1.F90)
! - [test 2](|classes|VTKFile/examples/WriteDataArrayTag_test_2.F90)
!
! See also: [[VTKFile_WriteDataArray_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArrayTag(obj, dataType, name, &
                                              numberOfComponents, content, &
                                              isTuples, isOffset, &
                                              numberOfTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: dataType
    !! VTK type of the values, for example "Float64" or "Int32".
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(I4B), INTENT(IN) :: numberOfComponents
    !! Number of components of the data
    TYPE(String), INTENT(IN), OPTIONAL :: content
    !! Text inside the tag. Not used if `isOffset` is true.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isOffset
    !! If true, write a self-closing tag with the `offset` attribute.
    !! Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfTuples
    !! Number of tuples of the data. Default is 1. Not used if
    !! `isTuples` is false.
  END SUBROUTINE VTKFile_WriteDataArrayTag
END INTERFACE

!----------------------------------------------------------------------------
!                                           WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes a rank 1 array of `REAL32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float32`.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank1_Real32(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL32), INTENT(IN) :: x(1:)
    !! The values to write
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is 1.
  END SUBROUTINE VTKFile_WriteDataArray_Rank1_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes a rank 1 array of `REAL64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float64`.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteDataArray_test_1.F90)
!   with `VTK_ASCII`
! - [test 2](|classes|VTKFile/examples/WriteDataArray_test_2.F90)
!   with `VTK_BINARY`
! - [test 3](|classes|VTKFile/examples/WriteDataArray_test_3.F90)
!   with `VTK_APPENDED`
! - [test 6](|classes|VTKFile/examples/WriteDataArray_test_6.F90)
!   with `isTuples`
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank1_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank1_Real64(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL64), INTENT(IN) :: x(1:)
    !! The values to write
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is 1.
  END SUBROUTINE VTKFile_WriteDataArray_Rank1_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes a rank 1 array of `INT8` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int8`.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank1_Int8(obj, name, x, &
                                                      isTuples, &
                                                      numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT8), INTENT(IN) :: x(1:)
    !! The values to write
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is 1.
  END SUBROUTINE VTKFile_WriteDataArray_Rank1_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes a rank 1 array of `INT16` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int16`.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank1_Int16(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT16), INTENT(IN) :: x(1:)
    !! The values to write
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is 1.
  END SUBROUTINE VTKFile_WriteDataArray_Rank1_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 1 array of `INT32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int32`.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteDataArray_test_1.F90)
!   with `VTK_ASCII`
! - [test 2](|classes|VTKFile/examples/WriteDataArray_test_2.F90)
!   with `VTK_BINARY`
! - [test 3](|classes|VTKFile/examples/WriteDataArray_test_3.F90)
!   with `VTK_APPENDED`
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank1_Int32(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT32), INTENT(IN) :: x(1:)
    !! The values to write
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is 1.
  END SUBROUTINE VTKFile_WriteDataArray_Rank1_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 1 array of `INT64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int64`.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/WriteDataArray_test_5.F90)
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank1_Int64(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT64), INTENT(IN) :: x(1:)
    !! The values to write
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is 1.
  END SUBROUTINE VTKFile_WriteDataArray_Rank1_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 2 array of `REAL32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float32`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank2_Real32(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL32), INTENT(IN) :: x(1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank2_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 2 array of `REAL64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float64`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteDataArray_test_1.F90)
!   with `VTK_ASCII`
! - [test 6](|classes|VTKFile/examples/WriteDataArray_test_6.F90)
!   with `isTuples`
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank2_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank2_Real64(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL64), INTENT(IN) :: x(1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank2_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 2 array of `INT8` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int8`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank2_Int8(obj, name, x, &
                                                      isTuples, &
                                                      numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank2_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 2 array of `INT16` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int16`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank2_Int16(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank2_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 2 array of `INT32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int32`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank2_Int32(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank2_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 2 array of `INT64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int64`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/WriteDataArray_test_5.F90)
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank2_Int64(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank2_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 3 array of `REAL32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float32`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank2_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank3_Real32(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL32), INTENT(IN) :: x(1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank3_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 3 array of `REAL64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float64`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank3_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank3_Real64(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL64), INTENT(IN) :: x(1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank3_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 3 array of `INT8` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int8`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank3_Int8(obj, name, x, &
                                                      isTuples, &
                                                      numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank3_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 3 array of `INT16` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int16`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank3_Int16(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank3_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 3 array of `INT32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int32`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank3_Int32(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank3_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 3 array of `INT64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int64`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank3_Int64(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank3_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 4 array of `REAL32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float32`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank3_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank4_Real32(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL32), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank4_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 4 array of `REAL64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Float64`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank4_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank4_Real64(obj, name, x, &
                                                        isTuples, &
                                                        numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL64), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank4_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 4 array of `INT8` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int8`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank4_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank4_Int8(obj, name, x, &
                                                      isTuples, &
                                                      numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank4_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 4 array of `INT16` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int16`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank4_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank4_Int16(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank4_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 4 array of `INT32` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int32`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank4_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank4_Int32(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank4_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank 4 array of `INT64` as a `DataArray` element.
!
! Writes the array `x` as a `DataArray` element of type `Int64`.
! The first index of `x` runs over the components.
! The values go out with the first index running fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_Rank4_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Rank4_Int64(obj, name, x, &
                                                       isTuples, &
                                                       numberOfComponents)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! The values to write. The first index runs over components.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numberOfComponents
    !! Number of components in the data. Default is `SIZE(x, 1)`.
  END SUBROUTINE VTKFile_WriteDataArray_Rank4_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 1 arrays of `REAL32` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Float32` with three components.
! The values go out interleaved: `x(1)`, `y(1)`, `z(1)`, then `x(2)`,
! `y(2)`, `z(2)`, and so forth. The three arrays must have the same size.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Real32(obj, name, x, y, &
                                                            z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL32), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    REAL(REAL32), INTENT(IN) :: y(1:)
    !! The second component of each tuple, `SIZE(y) = SIZE(x)`
    REAL(REAL32), INTENT(IN) :: z(1:)
    !! The third component of each tuple, `SIZE(z) = SIZE(x)`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 1 arrays of `REAL64` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Float64` with three components.
! The values go out interleaved: `x(1)`, `y(1)`, `z(1)`, then `x(2)`,
! `y(2)`, `z(2)`, and so forth. The three arrays must have the same size.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteDataArray_test_1.F90)
!   with `VTK_ASCII`
! - [test 6](|classes|VTKFile/examples/WriteDataArray_test_6.F90)
!   with `isTuples`
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank1_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Real64(obj, name, x, y, &
                                                            z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL64), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    REAL(REAL64), INTENT(IN) :: y(1:)
    !! The second component of each tuple, `SIZE(y) = SIZE(x)`
    REAL(REAL64), INTENT(IN) :: z(1:)
    !! The third component of each tuple, `SIZE(z) = SIZE(x)`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 1 arrays of `INT8` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int8` with three components.
! The values go out interleaved: `x(1)`, `y(1)`, `z(1)`, then `x(2)`,
! `y(2)`, `z(2)`, and so forth. The three arrays must have the same size.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int8(obj, name, x, y, &
                                                          z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT8), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT8), INTENT(IN) :: y(1:)
    !! The second component of each tuple, `SIZE(y) = SIZE(x)`
    INTEGER(INT8), INTENT(IN) :: z(1:)
    !! The third component of each tuple, `SIZE(z) = SIZE(x)`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 1 arrays of `INT16` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int16` with three components.
! The values go out interleaved: `x(1)`, `y(1)`, `z(1)`, then `x(2)`,
! `y(2)`, `z(2)`, and so forth. The three arrays must have the same size.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int16(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT16), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT16), INTENT(IN) :: y(1:)
    !! The second component of each tuple, `SIZE(y) = SIZE(x)`
    INTEGER(INT16), INTENT(IN) :: z(1:)
    !! The third component of each tuple, `SIZE(z) = SIZE(x)`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 1 arrays of `INT32` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int32` with three components.
! The values go out interleaved: `x(1)`, `y(1)`, `z(1)`, then `x(2)`,
! `y(2)`, `z(2)`, and so forth. The three arrays must have the same size.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int32(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT32), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT32), INTENT(IN) :: y(1:)
    !! The second component of each tuple, `SIZE(y) = SIZE(x)`
    INTEGER(INT32), INTENT(IN) :: z(1:)
    !! The third component of each tuple, `SIZE(z) = SIZE(x)`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 1 arrays of `INT64` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int64` with three components.
! The values go out interleaved: `x(1)`, `y(1)`, `z(1)`, then `x(2)`,
! `y(2)`, `z(2)`, and so forth. The three arrays must have the same size.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! Examples
!
! - [test 5](|classes|VTKFile/examples/WriteDataArray_test_5.F90)
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank1_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int64(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT64), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT64), INTENT(IN) :: y(1:)
    !! The second component of each tuple, `SIZE(y) = SIZE(x)`
    INTEGER(INT64), INTENT(IN) :: z(1:)
    !! The third component of each tuple, `SIZE(z) = SIZE(x)`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank1_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 2 arrays of `REAL32` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Float32` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Real32(obj, name, x, y, &
                                                            z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL32), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    REAL(REAL32), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL32), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 2 arrays of `REAL64` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Float64` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank2_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Real64(obj, name, x, y, &
                                                            z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL64), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    REAL(REAL64), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL64), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 2 arrays of `INT8` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int8` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int8(obj, name, x, y, &
                                                          z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT8), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT8), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 2 arrays of `INT16` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int16` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int16(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT16), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT16), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 2 arrays of `INT32` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int32` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int32(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT32), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT32), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 2 arrays of `INT64` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int64` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank2_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int64(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT64), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT64), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank2_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 3 arrays of `REAL32` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Float32` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Real32(obj, name, x, y, &
                                                            z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL32), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    REAL(REAL32), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL32), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Real32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 3 arrays of `REAL64` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Float64` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank3_Real32]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Real64(obj, name, x, y, &
                                                            z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    REAL(REAL64), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    REAL(REAL64), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL64), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Real64
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 3 arrays of `INT8` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int8` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int8(obj, name, x, y, &
                                                          z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT8), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT8), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int8
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 3 arrays of `INT16` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int16` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int16(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT16), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT16), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int16
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 3 arrays of `INT32` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int32` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int32(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT32), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT32), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int32
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteDataArray@dataArrayMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank 3 arrays of `INT64` as one 3-component
!   `DataArray` element.
!
! Writes the arrays `x`, `y` and `z` as one `DataArray` element of type
! `Int64` with three components.
! The three arrays must have the same shape.
! The values go out interleaved: `x`, `y` and `z` of the first point,
! then of the second point, and so forth. The points follow the array
! element order, so the first index runs fastest.
! This routine is one specific procedure of the generic `WriteDataArray`.
!
! The data format of the file decides where the values go.
!
! - `VTK_ASCII` and `VTK_BINARY`: the tag contains the values.
! - `VTK_APPENDED`: the tag holds the offset of the data. The values go
!   to the scratch file and `Close` writes them later. Files created with
!   `VTK_BINARY_APPENDED` use this format.
!
! See also: [[VTKFile_WriteDataArrayTag]],
! [[VTKFile_WriteDataArray_XYZ_Rank3_Real64]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int64(obj, name, x, y, &
                                                           z, isTuples)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! Name of the data array
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT64), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT64), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTuples
    !! If true, the tag has the attribute `NumberOfTuples`. It omits
    !! `NumberOfComponents` if that number is 1. Default is false.
  END SUBROUTINE VTKFile_WriteDataArray_XYZ_Rank3_Int64
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteDataArray@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes the `AppendedData` element from the scratch file.
!
! Does nothing unless the data format of the file is `VTK_APPENDED`.
! Otherwise it writes the `AppendedData` element in three steps.
!
! 1. Writes the start tag, with the attribute `encoding` set to the
!    encoding of the appended data.
! 2. Copies each data array from the scratch file into the element,
!    after a leading underscore. Each array has a 4-byte header with the
!    size of the data in bytes. The `raw` encoding gives the bytes of
!    the header and of the values. Any other encoding gives base64 text.
! 3. Writes the end tag.
!
! The `WriteDataArray` routines fill the scratch file earlier. `Close`
! calls this routine, so you seldom need to call it yourself.
!
! @note
! For the `raw` encoding, the routine closes the file and opens it again
! with stream access. The unit number `unitNo` changes.
! @endnote
!
! Changes:
!   - 2026-12-15: the `raw` encoding writes bytes and not ASCII text
!   - 2026-12-15: the end tag starts on a new line after base64 data
!
! Examples
!
! - [test 3](|classes|VTKFile/examples/WriteDataArray_test_3.F90)
!   with the default `VTK_BINARY_APPENDED`
! - [test 4](|classes|VTKFile/examples/WriteDataArray_test_4.F90)
!   with `VTK_RAW_APPENDED`
! - [test 7](|classes|VTKFile/examples/WriteDataArray_test_7.F90)
!   checks the lines of the base64 data and of the end tag
!
! See also: [[VTKFile_WriteDataArrayTag]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteDataArray_Appended(obj)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
  END SUBROUTINE VTKFile_WriteDataArray_Appended
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank-1 array to the scratch file.
!
! Appends one data array to the scratch file of the object.
! The record holds the size in bytes, a two-letter type tag, the number
! of values, and then the values.
! [[VTKFile_WriteDataArray_Appended]] later copies the record into the
! `AppendedData` element.
!
! @note
! `x` must be `REAL64`, `REAL32`, `INT64`, `INT32`, `INT16` or `INT8`.
! The routine skips any other type.
! @endnote
!
! Changes:
!   - 2026-12-15: writes `INT64` data without the `USE_Int64` option
!
! See also: [[VTKFile_WriteDataArray_Appended]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch1(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    CLASS(*), INTENT(IN) :: x(1:)
    !! The values to write
  END SUBROUTINE VTKFile_WriteToScratch1
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank-2 array to the scratch file.
!
! Appends one data array to the scratch file of the object.
! The record holds the size in bytes, a two-letter type tag, the number
! of values. The values follow in column-major order.
!
! @note
! `x` must be `REAL64`, `REAL32`, `INT64`, `INT32`, `INT16` or `INT8`.
! The routine skips any other type.
! @endnote
!
! Changes:
!   - 2026-12-15: writes `INT64` data without the `USE_Int64` option
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch2(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    CLASS(*), INTENT(IN) :: x(1:, 1:)
    !! The values to write
  END SUBROUTINE VTKFile_WriteToScratch2
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank-3 array to the scratch file.
!
! Appends one data array to the scratch file of the object.
! The record holds the size in bytes, a two-letter type tag, the number
! of values. The values follow in column-major order.
!
! @note
! `x` must be `REAL64`, `REAL32`, `INT64`, `INT32`, `INT16` or `INT8`.
! The routine skips any other type.
! @endnote
!
! Changes:
!   - 2026-12-15: writes `INT64` data without the `USE_Int64` option
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch3(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    CLASS(*), INTENT(IN) :: x(1:, 1:, 1:)
    !! The values to write
  END SUBROUTINE VTKFile_WriteToScratch3
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes a rank-4 array to the scratch file.
!
! Appends one data array to the scratch file of the object.
! The record holds the size in bytes, a two-letter type tag, the number
! of values. The values follow in column-major order.
!
! @note
! `x` must be `REAL64`, `REAL32`, `INT64`, `INT32`, `INT16` or `INT8`.
! The routine skips any other type.
! @endnote
!
! Changes:
!   - 2026-12-15: writes `INT64` data without the `USE_Int64` option
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch4(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    CLASS(*), INTENT(IN) :: x(1:, 1:, 1:, 1:)
    !! The values to write
  END SUBROUTINE VTKFile_WriteToScratch4
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three `REAL64` vectors to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i), y(i), z(i))` one after another,
! for `i` from 1 to `SIZE(x)`.
! The vectors `x`, `y` and `z` must have the same size.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch5(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL64), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    REAL(REAL64), INTENT(IN) :: y(1:)
    !! The second component of each tuple, same size as `x`
    REAL(REAL64), INTENT(IN) :: z(1:)
    !! The third component of each tuple, same size as `x`
  END SUBROUTINE VTKFile_WriteToScratch5
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three `REAL32` vectors to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i), y(i), z(i))` one after another,
! for `i` from 1 to `SIZE(x)`.
! The vectors `x`, `y` and `z` must have the same size.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch6(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL32), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    REAL(REAL32), INTENT(IN) :: y(1:)
    !! The second component of each tuple, same size as `x`
    REAL(REAL32), INTENT(IN) :: z(1:)
    !! The third component of each tuple, same size as `x`
  END SUBROUTINE VTKFile_WriteToScratch6
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three `INT64` vectors to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i), y(i), z(i))` one after another,
! for `i` from 1 to `SIZE(x)`.
! The vectors `x`, `y` and `z` must have the same size.
!
! Changes:
!   - 2026-12-15: writes the data without the `USE_Int64` option
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch7(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT64), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT64), INTENT(IN) :: y(1:)
    !! The second component of each tuple, same size as `x`
    INTEGER(INT64), INTENT(IN) :: z(1:)
    !! The third component of each tuple, same size as `x`
  END SUBROUTINE VTKFile_WriteToScratch7
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three `INT32` vectors to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i), y(i), z(i))` one after another,
! for `i` from 1 to `SIZE(x)`.
! The vectors `x`, `y` and `z` must have the same size.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch8(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT32), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT32), INTENT(IN) :: y(1:)
    !! The second component of each tuple, same size as `x`
    INTEGER(INT32), INTENT(IN) :: z(1:)
    !! The third component of each tuple, same size as `x`
  END SUBROUTINE VTKFile_WriteToScratch8
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three `INT16` vectors to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i), y(i), z(i))` one after another,
! for `i` from 1 to `SIZE(x)`.
! The vectors `x`, `y` and `z` must have the same size.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch9(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT16), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT16), INTENT(IN) :: y(1:)
    !! The second component of each tuple, same size as `x`
    INTEGER(INT16), INTENT(IN) :: z(1:)
    !! The third component of each tuple, same size as `x`
  END SUBROUTINE VTKFile_WriteToScratch9
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three `INT8` vectors to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i), y(i), z(i))` one after another,
! for `i` from 1 to `SIZE(x)`.
! The vectors `x`, `y` and `z` must have the same size.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch10(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT8), INTENT(IN) :: x(1:)
    !! The first component of each tuple
    INTEGER(INT8), INTENT(IN) :: y(1:)
    !! The second component of each tuple, same size as `x`
    INTEGER(INT8), INTENT(IN) :: z(1:)
    !! The third component of each tuple, same size as `x`
  END SUBROUTINE VTKFile_WriteToScratch10
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-2 `REAL64` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j), y(i,j), z(i,j))` one after another.
! The index `i` runs fastest.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch11(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL64), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    REAL(REAL64), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL64), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch11
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-2 `REAL32` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j), y(i,j), z(i,j))` one after another.
! The index `i` runs fastest.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch12(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL32), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    REAL(REAL32), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL32), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch12
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-2 `INT64` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j), y(i,j), z(i,j))` one after another.
! The index `i` runs fastest.
! The arrays `x`, `y` and `z` must have the same shape.
!
! Changes:
!   - 2026-12-15: writes the data without the `USE_Int64` option
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch13(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT64), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT64), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch13
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-2 `INT32` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j), y(i,j), z(i,j))` one after another.
! The index `i` runs fastest.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch14(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT32), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT32), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch14
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-2 `INT16` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j), y(i,j), z(i,j))` one after another.
! The index `i` runs fastest.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch15(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT16), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT16), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch15
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-2 `INT8` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j), y(i,j), z(i,j))` one after another.
! The index `i` runs fastest.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch16(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:)
    !! The first component of each tuple
    INTEGER(INT8), INTENT(IN) :: y(1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT8), INTENT(IN) :: z(1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch16
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-3 `REAL64` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j,k), y(i,j,k), z(i,j,k))` one after
! another.
! The index `i` runs fastest, then `j`, then `k`.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch17(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL64), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    REAL(REAL64), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL64), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch17
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-3 `REAL32` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j,k), y(i,j,k), z(i,j,k))` one after
! another.
! The index `i` runs fastest, then `j`, then `k`.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch18(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL32), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    REAL(REAL32), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    REAL(REAL32), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch18
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-3 `INT64` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j,k), y(i,j,k), z(i,j,k))` one after
! another.
! The index `i` runs fastest, then `j`, then `k`.
! The arrays `x`, `y` and `z` must have the same shape.
!
! Changes:
!   - 2026-12-15: writes the data without the `USE_Int64` option
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch19(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT64), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT64), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT64), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch19
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-3 `INT32` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j,k), y(i,j,k), z(i,j,k))` one after
! another.
! The index `i` runs fastest, then `j`, then `k`.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch20(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT32), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT32), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT32), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch20
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-3 `INT16` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j,k), y(i,j,k), z(i,j,k))` one after
! another.
! The index `i` runs fastest, then `j`, then `k`.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch21(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT16), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT16), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT16), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch21
END INTERFACE

!----------------------------------------------------------------------------
!                                    WriteToScratch@dataArrayAppendedMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Writes three rank-3 `INT8` arrays to the scratch file as tuples.
!
! Appends one data array to the scratch file of the object.
! The array holds the tuples `(x(i,j,k), y(i,j,k), z(i,j,k))` one after
! another.
! The index `i` runs fastest, then `j`, then `k`.
! The arrays `x`, `y` and `z` must have the same shape.
!
! See also: [[VTKFile_WriteToScratch1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteToScratch22(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(INT8), INTENT(IN) :: x(1:, 1:, 1:)
    !! The first component of each tuple
    INTEGER(INT8), INTENT(IN) :: y(1:, 1:, 1:)
    !! The second component of each tuple, same shape as `x`
    INTEGER(INT8), INTENT(IN) :: z(1:, 1:, 1:)
    !! The third component of each tuple, same shape as `x`
  END SUBROUTINE VTKFile_WriteToScratch22
END INTERFACE

!----------------------------------------------------------------------------
!                                          WriteFielddata@FielddataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes one named scalar as a data array of field data.
!
! Writes a `DataArray` element with the given name and one tuple.
! Use it between the calls that open and close the `FieldData` element.
! A typical use is to store the time of a time step.
!
! The type of `x` must be `REAL64`, `REAL32`, `INT8`, `INT16`, `INT32`
! or `INT64`. For any other type the routine writes nothing.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteFieldData_test_1.F90)
!
! See also: [[VTKFile_WriteFielddata_2]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteFielddata_1(obj, name, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: name
    !! The name of the data array
    CLASS(*), INTENT(IN) :: x
    !! The scalar value to write
  END SUBROUTINE VTKFile_WriteFielddata_1
END INTERFACE

!----------------------------------------------------------------------------
!                                          WriteFielddata@FielddataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Opens or closes the `FieldData` element.
!
! Writes the start tag of `FieldData` when `action` is "OPEN".
! Writes the end tag when `action` is "CLOSE".
! The comparison ignores case.
! Any other value of `action` writes nothing.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WriteFieldData_test_1.F90)
!
! See also: [[VTKFile_WriteFielddata_1]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WriteFielddata_2(obj, action)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    TYPE(String), INTENT(IN) :: action
    !! "OPEN" writes the start tag, "CLOSE" writes the end tag
  END SUBROUTINE VTKFile_WriteFielddata_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   WritePiece@PieceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes the start tag of a `Piece` for a structured data set.
!
! Use it for rectilinear grids, structured grids and image data.
! The tag holds the attribute `Extent`.
! Entries of `extent` that you do not give stay zero.
!
! The routine also handles the parallel forms of these types.
! Their tag holds `Extent` and the attribute `Source`.
! `Source` is the name of the file that stores the piece.
!
! For parallel unstructured grids and parallel poly data, the tag holds
! `Source` and no `Extent`.
!
! @note
! The parallel data structure types need `srcFileName`.
! Debug builds check this. Release builds do not.
! @endnote
!
! Changes:
!   - 2026-12-15: supports parallel image data
!   - 2026-12-15: writes the numbers without padding blanks
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WritePiece_test_1.F90)
! - [test 2](|classes|VTKFile/examples/WritePiece_test_2.F90)
! - [test 3](|classes|VTKFile/examples/WritePiece_test_3.F90)
!
! See also: [[VTKFile_WritePiece_4]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePiece_1(obj, extent, srcFileName)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(I4B), INTENT(IN) :: extent(:)
    !! The extent of the piece, at most 6 entries
    !! `[x1, x2, y1, y2, z1, z2]`
    CHARACTER(*), INTENT(IN), OPTIONAL :: srcFileName
    !! The file that stores the piece, needed for parallel data sets
  END SUBROUTINE VTKFile_WritePiece_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   WritePiece@PieceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes the start tag of a `Piece` for an unstructured grid.
!
! The tag holds the attributes `NumberOfPoints` and `NumberOfCells`.
! The data structure type of `obj` must be `VTK_UnstructuredGrid`.
! For any other type the routine raises an error.
!
! Changes:
!   - 2026-12-15: writes the numbers without padding blanks
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WritePiece_test_1.F90)
! - [test 3](|classes|VTKFile/examples/WritePiece_test_3.F90)
!
! See also: [[VTKFile_WritePiece_4]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePiece_2(obj, nPoints, nCells)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(I4B), INTENT(IN) :: nPoints
    !! The number of points in the piece
    INTEGER(I4B), INTENT(IN) :: nCells
    !! The number of cells in the piece
  END SUBROUTINE VTKFile_WritePiece_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                   WritePiece@PieceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes the start tag of a `Piece` for poly data.
!
! The tag holds the attributes `NumberOfPoints`, `NumberOfVerts`,
! `NumberOfLines`, `NumberOfStrips` and `NumberOfPolys`.
! The data structure type of `obj` must be `VTK_PolyData`.
! For any other type the routine raises an error.
!
! Changes:
!   - 2026-12-15: writes the numbers without padding blanks
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WritePiece_test_1.F90)
! - [test 3](|classes|VTKFile/examples/WritePiece_test_3.F90)
!
! See also: [[VTKFile_WritePiece_4]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePiece_3(obj, nPoints, nVerts, nLines, &
                                         nStrips, nPolys)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    INTEGER(I4B), INTENT(IN) :: nPoints
    !! The number of points in the piece
    INTEGER(I4B), INTENT(IN) :: nVerts
    !! The number of vertex cells
    INTEGER(I4B), INTENT(IN) :: nLines
    !! The number of line cells
    INTEGER(I4B), INTENT(IN) :: nStrips
    !! The number of triangle strips
    INTEGER(I4B), INTENT(IN) :: nPolys
    !! The number of polygons
  END SUBROUTINE VTKFile_WritePiece_3
END INTERFACE

!----------------------------------------------------------------------------
!                                                   WritePiece@PieceMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes the end tag of a `Piece`.
!
! Call it after you have written all the data of the piece.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WritePiece_test_1.F90)
!
! See also: [[VTKFile_WritePiece_1]], [[VTKFile_WritePiece_2]],
! [[VTKFile_WritePiece_3]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePiece_4(obj)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
  END SUBROUTINE VTKFile_WritePiece_4
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as three `REAL64` vectors.
!
! For a rectilinear grid, it writes a `Coordinates` element.
! It holds three data arrays named `X`, `Y` and `Z`.
!
! For a structured grid, an unstructured grid or poly data, it writes a
! `Points` element.
! It holds one data array named `Points` with three components per point.
!
! For any other data structure type the routine raises an error.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WritePoints_test_1.F90)
!
! See also: [[VTKFile_WritePoints_3]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_1(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL64), INTENT(IN) :: x(:)
    !! The x coordinates
    REAL(REAL64), INTENT(IN) :: y(:)
    !! The y coordinates, same size as `x`
    REAL(REAL64), INTENT(IN) :: z(:)
    !! The z coordinates, same size as `x`
  END SUBROUTINE VTKFile_WritePoints_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as three `REAL32` vectors.
!
! For a rectilinear grid, it writes a `Coordinates` element.
! It holds three data arrays named `X`, `Y` and `Z`.
!
! For a structured grid, an unstructured grid or poly data, it writes a
! `Points` element.
! It holds one data array named `Points` with three components per point.
!
! For any other data structure type the routine raises an error.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WritePoints_test_1.F90)
!
! See also: [[VTKFile_WritePoints_3]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_2(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL32), INTENT(IN) :: x(:)
    !! The x coordinates
    REAL(REAL32), INTENT(IN) :: y(:)
    !! The y coordinates, same size as `x`
    REAL(REAL32), INTENT(IN) :: z(:)
    !! The z coordinates, same size as `x`
  END SUBROUTINE VTKFile_WritePoints_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as one rank 2 `REAL64` array.
!
! For a rectilinear grid, it writes a `Coordinates` element.
! It holds three data arrays named `X`, `Y` and `Z`.
! They take the rows 1, 2 and 3 of `x`.
!
! For a structured grid, an unstructured grid or poly data, it writes a
! `Points` element.
! It holds one data array named `Points` with three components per point.
!
! For any other data structure type the routine raises an error.
!
! Examples
!
! - [test 1](|classes|VTKFile/examples/WritePoints_test_1.F90)
!
! See also: [[VTKFile_WritePoints_1]], [[VTKFile_WritePoints_4]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_3(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL64), INTENT(IN) :: x(1:, 1:)
    !! The coordinates, `x(3, nPoints)`
  END SUBROUTINE VTKFile_WritePoints_3
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as one rank 2 `REAL32` array.
!
! For a rectilinear grid, it writes a `Coordinates` element.
! It holds three data arrays named `X`, `Y` and `Z`.
! They take the rows 1, 2 and 3 of `x`.
!
! For a structured grid, an unstructured grid or poly data, it writes a
! `Points` element.
! It holds one data array named `Points` with three components per point.
!
! For any other data structure type the routine raises an error.
!
! See also: [[VTKFile_WritePoints_3]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_4(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL32), INTENT(IN) :: x(1:, 1:)
    !! The coordinates, `x(3, nPoints)`
  END SUBROUTINE VTKFile_WritePoints_4
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as three rank 3 `REAL64` arrays.
!
! Writes a `Points` element with one data array named `Points`.
! It has three components per point.
! The arrays `x`, `y` and `z` hold the coordinates on a 3D grid of points.
! The data structure type of `obj` must be `VTK_StructuredGrid`,
! `VTK_UnstructuredGrid` or `VTK_PolyData`.
! For any other type, including `VTK_RectilinearGrid`, the routine raises
! an error.
!
! See also: [[VTKFile_WritePoints_6]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_5(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL64), INTENT(IN) :: x(:, :, :)
    !! The x coordinates
    REAL(REAL64), INTENT(IN) :: y(:, :, :)
    !! The y coordinates, same shape as `x`
    REAL(REAL64), INTENT(IN) :: z(:, :, :)
    !! The z coordinates, same shape as `x`
  END SUBROUTINE VTKFile_WritePoints_5
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as three rank 3 `REAL32` arrays.
!
! Writes a `Points` element with one data array named `Points`.
! It has three components per point.
! The arrays `x`, `y` and `z` hold the coordinates on a 3D grid of points.
! The data structure type of `obj` must be `VTK_StructuredGrid`,
! `VTK_UnstructuredGrid` or `VTK_PolyData`.
! For any other type, including `VTK_RectilinearGrid`, the routine raises
! an error.
!
! See also: [[VTKFile_WritePoints_5]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_6(obj, x, y, z)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL32), INTENT(IN) :: x(:, :, :)
    !! The x coordinates
    REAL(REAL32), INTENT(IN) :: y(:, :, :)
    !! The y coordinates, same shape as `x`
    REAL(REAL32), INTENT(IN) :: z(:, :, :)
    !! The z coordinates, same shape as `x`
  END SUBROUTINE VTKFile_WritePoints_6
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as one rank 4 `REAL64` array.
!
! Writes a `Points` element with one data array named `Points`.
! The first index of `x` runs over the three coordinates.
! The data structure type of `obj` must be `VTK_StructuredGrid`,
! `VTK_UnstructuredGrid` or `VTK_PolyData`.
! For any other type the routine raises an error.
!
! @note
! This routine is not bound to `VTKFile_` and not part of the generic
! `WritePoints`. The module does not make it public, so code outside
! the module cannot call it.
! @endnote
!
! See also: [[VTKFile_WritePoints_8]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_7(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL64), INTENT(IN) :: x(:, :, :, :)
    !! The coordinates, `x(3, ni, nj, nk)`
  END SUBROUTINE VTKFile_WritePoints_7
END INTERFACE

!----------------------------------------------------------------------------
!                                                WritePoints@PointsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-15
! summary: Writes point coordinates given as one rank 4 `REAL32` array.
!
! Writes a `Points` element with one data array named `Points`.
! The first index of `x` runs over the three coordinates.
! The data structure type of `obj` must be `VTK_StructuredGrid`,
! `VTK_UnstructuredGrid` or `VTK_PolyData`.
! For any other type the routine raises an error.
!
! @note
! This routine is not bound to `VTKFile_` and not part of the generic
! `WritePoints`. The module does not make it public, so code outside
! the module cannot call it.
! @endnote
!
! See also: [[VTKFile_WritePoints_7]]

INTERFACE
  MODULE SUBROUTINE VTKFile_WritePoints_8(obj, x)
    CLASS(VTKFile_), INTENT(INOUT) :: obj
    !! The VTK file object
    REAL(REAL32), INTENT(IN) :: x(:, :, :, :)
    !! The coordinates, `x(3, ni, nj, nk)`
  END SUBROUTINE VTKFile_WritePoints_8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE VTKFile_Class
