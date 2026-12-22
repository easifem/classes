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
! date: 2021-05-08
! summary: HDF5 file class
!
! This module defines HDF5File_, which reads and writes HDF5 files.

MODULE HDF5File_Class
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP, I4B, LGT
USE GlobalData, ONLY: REAL32, REAL64
USE GlobalData, ONLY: INT16, INT32, INT64, INT8
USE HDF5, ONLY: HID_T, HSIZE_T, HSSIZE_T
USE String_Class, ONLY: String
! USE H5LT
! USE H5Fortran
USE AbstractFile_Class, ONLY: AbstractFile_
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

PRIVATE
PUBLIC :: HDF5File_
PUBLIC :: HDF5FilePointer_
PUBLIC :: HDF5ChunkPolicy_
! PUBLIC :: HDF5Open, HDF5Close, HDF5Quiet

INTEGER(I4B), PARAMETER :: MAXSTRLEN = 1024
INTEGER(I4B), SAVE :: nhdf5fileinuse = 0
!! Variable for keeping track of the number of hdf5 files initialized
!! This variable will be used in logic to call the h5close_f(error)
!! which closes the interface.
LOGICAL(LGT), SAVE :: libh5Open = math%no
!! Variable to make sure that the hdf5 interface was opened, and thus
!! can then be closed.

!----------------------------------------------------------------------------
!                                                           HDF5ChunkPolicy_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Layout and compression settings of the datasets of an HDF5 file
!
! `HDF5ChunkPolicy_` controls how `Write` stores a dataset.
! Pass it to `Initiate`. Without it, the default values apply.
!
! A dataset with at least `minBytes` bytes of data is chunked. It is also
! compressed if `deflateLevel >= 0`. Smaller datasets and all scalars are
! stored contiguously.
!
! A chunk has at most `targetBytes` bytes. The chunk starts as the whole
! dataset. Then the last dimension, the slowest one, is reduced first. So a
! chunk holds whole columns whenever possible.
!
! With `chunkMethod` 1, the cut dimension is split into equal parts. The
! last chunk is then almost full. With `chunkMethod` 2, the chunk is as
! large as possible. The last chunk can then be partly empty.
!
! If `shuffle` is true and an element has more than one byte, the shuffle
! filter runs before the deflate filter. This usually improves the
! compression of numeric data.
!
! Components:
!
! - `targetBytes`: target size of a chunk in bytes. The default is 1 MiB.
! - `minBytes`: datasets with less data are not chunked or compressed.
!   The default is 64 KiB.
! - `stepsPerChunk`: number of `Append` calls per chunk of an extendable
!   dataset. The default is 1. The chunk grows to at least `minBytes`
!   and stays within `targetBytes`.
! - `shuffle`: apply the shuffle filter before deflate. The default is true.
! - `deflateLevel`: gzip compression level from 0 to 9. The value -1 means
!   no compression. The default is 1.
! - `chunkMethod`: 1 for uniform chunks, the default. 2 for the largest
!   chunk that fits `targetBytes`.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ChunkPolicy_test_1.F90)
!
! See also: [[obj_Initiate]], [[compute_chunk_size]], [[obj_GetChunkSize]],
!   [[obj_IsCompressed]]

TYPE :: HDF5ChunkPolicy_
  INTEGER(INT64) :: targetBytes = 1048576_INT64
  !! target size of a chunk in bytes (about 1 MiB)
  INTEGER(INT64) :: minBytes = 65536_INT64
  !! datasets with less data are not chunked or compressed
  INTEGER(I4B) :: stepsPerChunk = 1
  !! calls of Append per chunk of an extendable dataset
  LOGICAL(LGT) :: shuffle = .TRUE.
  !! apply the shuffle filter before deflate
  INTEGER(I4B) :: deflateLevel = 1
  !! gzip compression level [0-9]; -1 means no compression
  INTEGER(I4B) :: chunkMethod = 1
  !! 1 - uniform chunks of equal size along the cut dimension.
  !! This gives the least padding.
  !! 2 - largest chunk that fits `targetBytes`.
  !! The last chunk can be partly empty.
END TYPE HDF5ChunkPolicy_

!----------------------------------------------------------------------------
!                                                                  HDF5File_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: HDF5 file
!
! `HDF5File_` reads and writes HDF5 binary files.
! It extends `AbstractFile_`.
!
! Use a file in four steps.
!
! 1. `Initiate` sets the file name and the access mode.
! 2. `Open` opens the file.
! 3. Read and write calls access the data.
! 4. `Deallocate` closes the file.
!
! The access modes are `NEW`, `READ`, `WRITE` and `OVERWRITE`. See
! `Initiate`. Data lives in datasets. A path such as
! `"/group/subgroup/data"` names a dataset. `Mkdir` and `Mkalldir` create
! groups. `Write` creates missing groups.
!
! - `Write` writes `Real64`, `Real32` and `Int32` data of rank 0 to 7.
!   It also writes logical and `String` data of rank 0 to 3, and character
!   variables.
! - `Read` reads the same data and allocates the array. Logical and
!   `String` arrays go up to rank 3.
! - `Read_` reads into an array that you allocated. It returns the extent
!   of the data. It handles rank 1 to 7 for `Real64`, `Real32` and `Int32`.
!   It handles rank 1 to 3 for logical and `String`.
! - `WriteAttribute` and `ReadAttribute` handle attributes of groups and
!   datasets.
!
! Storage of logical and `String` data, in datasets and attributes:
!
! - Logical values are stored as the HDF5 enum `{FALSE=0, TRUE=1}` on an
!   8-bit integer. The Python package h5py reads it as bool. `Read` also
!   accepts the characters `T` and `F` of older files, and integers where
!   0 is false.
! - A `String` array is stored as fixed-length strings. The length is that
!   of the longest string. Shorter strings are padded with NUL characters.
!   `Read` removes the padding. Trailing blanks of a value are not kept.
!
! Components:
!
! - `isInit`: true if the object is initiated
! - `hasCompression`: true if datasets are written with compression, that
!   is, if `chunkPolicy%deflateLevel >= 0`
! - `chunkPolicy`: layout and compression settings, see `HDF5ChunkPolicy_`
! - `libverLow`: lower bound of the file format version of a new file.
!   Allowed values are 110 (default), 18, 112, 114 and 200. The value 0
!   uses the default of the HDF5 library.
! - `compactBytes`: datasets with less data are stored in their object
!   header, unless they are chunked. The default is 4096.
! - `newstat`: true if `Open` must create the file
! - `fullname`: full name of the file
! - `unitno`: Fortran unit number, used only to delete the file
! - `overwriteStat`: true if datasets can be overwritten
! - `file_id`: file id given by the HDF5 library
!
! See also: [[obj_Initiate]], [[obj_Open]], [[obj_Write_d1]], [[obj_Read_d1]],
!   [[obj_Read__d1]]

TYPE, EXTENDS(AbstractFile_) :: HDF5File_
  LOGICAL(LGT) :: isInit = math%no
  !! Initialization status
  LOGICAL(LGT) :: hasCompression = math%no
  !! Whether or not the file uses compression for writing
  TYPE(HDF5ChunkPolicy_), PRIVATE :: chunkPolicy
  !! layout and compression settings of the datasets
  INTEGER(I4B), PRIVATE :: libverLow = 110
  !! lower bound of the file format version of a new file.
  !! Allowed values are 0 (library default), 18, 110 (default), 112,
  !! 114 and 200.
  INTEGER(INT64), PRIVATE :: compactBytes = 4096_INT64
  !! datasets with less data use the compact layout
  LOGICAL(LGT), PRIVATE :: newstat = math%no
  !! The 'new' status of a file
  TYPE(String) :: fullname
  !! full name of the file
  INTEGER(I4B), PRIVATE :: unitno = math%minus_one_i
  !! unit number of the file
  !TYPE(MPI_EnvType),POINTER  :: pe => NULL()
  LOGICAL(LGT), PRIVATE :: overwriteStat = math%no
  !! When .TRUE., file data can be overwritten
  INTEGER(HID_T) :: file_id = math%zero_i
  !! File id assigned by the HDF5 library when file is opened
CONTAINS
  !@ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns true if the object is initiated
  PROCEDURE, PUBLIC, PASS(Obj) :: OPEN => obj_Open
  !! Open the file
  PROCEDURE, PUBLIC, PASS(Obj) :: CLOSE => obj_Close
  !! Close the file
  PROCEDURE, PUBLIC, PASS(Obj) :: Delete => obj_Delete
  !! Delete the file from disk
  PROCEDURE, PUBLIC, PASS(Obj) :: Initiate => obj_Initiate
  !! Initiate the file object
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the file object
  PROCEDURE, PUBLIC, PASS(Obj) :: SetOverwriteStat => &
    obj_SetOverwriteStat
  !! Set whether datasets can be overwritten
  PROCEDURE, PUBLIC, PASS(Obj) :: GetUnitNo => obj_GetUnitNo
  !! Get the unit number
  PROCEDURE, PUBLIC, PASS(Obj) :: IsNew => obj_IsNew
  !! Returns true if the file is new
  PROCEDURE, PUBLIC, PASS(Obj) :: SetNewStat => obj_SetNewStat
  !! Set whether the file is new
  PROCEDURE, PUBLIC, PASS(Obj) :: Ls => obj_Ls
  !! List the contents of a group
  PROCEDURE, PUBLIC, PASS(Obj) :: Mkdir => obj_Mkdir
  !! Create a group
  PROCEDURE, PUBLIC, PASS(Obj) :: Mkalldir => obj_Mkalldir
  !! Create a group and its parents
  PROCEDURE, PUBLIC, PASS(Obj) :: Ngrp => obj_Ngrp
  !! Number of objects in a group
  PROCEDURE, PUBLIC, PASS(Obj) :: IsGroup => obj_IsGroup
  !! Returns true if a path is a group
  PROCEDURE, PUBLIC, PASS(Obj) :: PathExists => obj_PathExists
  !! Returns true if a path exists
  PROCEDURE, PUBLIC, PASS(Obj) :: CreateHardLink => obj_CreateHardLink
  !! Create a hard link
  PROCEDURE, PUBLIC, PASS(Obj) :: GetChunkSize => obj_GetChunkSize
  !! Get the chunk size of a dataset
  PROCEDURE, PUBLIC, PASS(Obj) :: IsCompressed => obj_IsCompressed
  !! Returns true if compression is used

  !@WriteMethods
  PROCEDURE, PRIVATE, PASS(Obj) :: &
    obj_Write_d0, obj_Write_d1, obj_Write_d2, &
    obj_Write_d3, obj_Write_d4, obj_Write_d5, &
    obj_Write_d6, obj_Write_d7, &
    obj_Write_s0, obj_Write_s1, obj_Write_s2, &
    obj_Write_s3, obj_Write_s4, obj_Write_s5, &
    obj_Write_s6, obj_Write_s7, &
    obj_Write_b0, obj_Write_b1, obj_Write_b2, &
    obj_Write_b3, &
    obj_Write_n0, obj_Write_n1, obj_Write_n2, &
    obj_Write_n3, obj_Write_n4, obj_Write_n5, &
    obj_Write_n6, obj_Write_n7, &
    obj_Write_st0, obj_Write_st1, obj_Write_st1_helper, &
    obj_Write_st2, obj_Write_st2_helper, &
    obj_Write_st3, obj_Write_st3_helper, &
    obj_Write_c1
  !! Specific procedures of WRITE
  GENERIC, PUBLIC :: WRITE => &
    obj_Write_d0, obj_Write_d1, obj_Write_d2, &
    obj_Write_d3, obj_Write_d4, obj_Write_d5, &
    obj_Write_d6, obj_Write_d7, &
    obj_Write_s0, obj_Write_s1, obj_Write_s2, &
    obj_Write_s3, obj_Write_s4, obj_Write_s5, &
    obj_Write_s6, obj_Write_s7, &
    obj_Write_b0, obj_Write_b1, obj_Write_b2, &
    obj_Write_b3, &
    obj_Write_n0, obj_Write_n1, obj_Write_n2, &
    obj_Write_n3, obj_Write_n4, obj_Write_n5, &
    obj_Write_n6, obj_Write_n7, &
    obj_Write_st0, obj_Write_st1, obj_Write_st1_helper, &
    obj_Write_st2, obj_Write_st2_helper, &
    obj_Write_st3, obj_Write_st3_helper, &
    obj_Write_c1
  !! Write data to a dataset

  !@ReadMethods
  PROCEDURE, PRIVATE, PASS(Obj) :: &
    obj_Read_d0, obj_Read_d1, obj_Read_d2, &
    obj_Read_d3, obj_Read_d4, obj_Read_d5, &
    obj_Read_d6, obj_Read_d7, &
    obj_Read_s0, obj_Read_s1, obj_Read_s2, &
    obj_Read_s3, obj_Read_s4, obj_Read_s5, &
    obj_Read_s6, obj_Read_s7, &
    obj_Read_n0, obj_Read_n1, obj_Read_n2, &
    obj_Read_n3, obj_Read_n4, obj_Read_n5, &
    obj_Read_n6, obj_Read_n7, &
    obj_Read_st0, obj_Read_st0_helper, &
    obj_Read_st1, obj_Read_st1_helper, &
    obj_Read_st2, obj_Read_st2_helper, &
    obj_Read_st3, obj_Read_st3_helper, &
    obj_Read_c1, obj_Read_b0, obj_Read_b1, &
    obj_Read_b2, obj_Read_b3
  !! Specific procedures of READ
  GENERIC, PUBLIC :: READ => &
    obj_Read_d0, obj_Read_d1, obj_Read_d2, &
    obj_Read_d3, obj_Read_d4, obj_Read_d5, &
    obj_Read_d6, obj_Read_d7, &
    obj_Read_s0, obj_Read_s1, obj_Read_s2, &
    obj_Read_s3, obj_Read_s4, obj_Read_s5, &
    obj_Read_s6, obj_Read_s7, &
    obj_Read_n0, obj_Read_n1, obj_Read_n2, &
    obj_Read_n3, obj_Read_n4, obj_Read_n5, &
    obj_Read_n6, obj_Read_n7, &
    obj_Read_st0, obj_Read_st0_helper, &
    obj_Read_st1, obj_Read_st1_helper, &
    obj_Read_st2, obj_Read_st2_helper, &
    obj_Read_st3, obj_Read_st3_helper, &
    obj_Read_c1, obj_Read_b0, obj_Read_b1, &
    obj_Read_b2, obj_Read_b3
  !! Read data from a dataset
  PROCEDURE, PRIVATE, PASS(Obj) :: &
    obj_Read__d1, obj_Read__d2, obj_Read__d3, &
    obj_Read__d4, obj_Read__d5, obj_Read__d6, &
    obj_Read__d7, &
    obj_Read__s1, obj_Read__s2, obj_Read__s3, &
    obj_Read__s4, obj_Read__s5, obj_Read__s6, &
    obj_Read__s7, &
    obj_Read__n1, obj_Read__n2, obj_Read__n3, &
    obj_Read__n4, obj_Read__n5, obj_Read__n6, &
    obj_Read__n7, &
    obj_Read__b1, obj_Read__b2, obj_Read__b3, &
    obj_Read__st1, obj_Read__st2, obj_Read__st3
  !! Specific procedures of `READ_`
  GENERIC, PUBLIC :: READ_ => &
    obj_Read__d1, obj_Read__d2, obj_Read__d3, &
    obj_Read__d4, obj_Read__d5, obj_Read__d6, &
    obj_Read__d7, &
    obj_Read__s1, obj_Read__s2, obj_Read__s3, &
    obj_Read__s4, obj_Read__s5, obj_Read__s6, &
    obj_Read__s7, &
    obj_Read__n1, obj_Read__n2, obj_Read__n3, &
    obj_Read__n4, obj_Read__n5, obj_Read__n6, &
    obj_Read__n7, &
    obj_Read__b1, obj_Read__b2, obj_Read__b3, &
    obj_Read__st1, obj_Read__st2, obj_Read__st3
  !! Read data without allocating the array

  !@WriteAttributeMethods
  PROCEDURE, PRIVATE, PASS(Obj) :: &
    obj_WriteAttribute_st0, obj_WriteAttribute_c0, &
    obj_WriteAttribute_i0, obj_WriteAttribute_d0, &
    obj_WriteAttribute_b0, obj_WriteAttribute_i1, &
    obj_WriteAttribute_d1, obj_WriteAttribute_b1, &
    obj_WriteAttribute_st1
  !! Specific procedures of WriteAttribute
  GENERIC, PUBLIC :: WriteAttribute => &
    obj_WriteAttribute_st0, obj_WriteAttribute_c0, &
    obj_WriteAttribute_i0, obj_WriteAttribute_d0, &
    obj_WriteAttribute_b0, obj_WriteAttribute_i1, &
    obj_WriteAttribute_d1, obj_WriteAttribute_b1, &
    obj_WriteAttribute_st1
  !! Write an attribute

  !@ReadAttributeMethods
  PROCEDURE, PRIVATE, PASS(Obj) :: &
    obj_ReadAttribute_st0, obj_ReadAttribute_c0, &
    obj_ReadAttribute_i0, obj_ReadAttribute_d0, &
    obj_ReadAttribute_b0, obj_ReadAttribute_i1, &
    obj_ReadAttribute_d1, obj_ReadAttribute_b1, &
    obj_ReadAttribute_st1
  !! Specific procedures of ReadAttribute
  GENERIC, PUBLIC :: ReadAttribute => &
    obj_ReadAttribute_st0, obj_ReadAttribute_c0, &
    obj_ReadAttribute_i0, obj_ReadAttribute_d0, &
    obj_ReadAttribute_b0, obj_ReadAttribute_i1, &
    obj_ReadAttribute_d1, obj_ReadAttribute_b1, &
    obj_ReadAttribute_st1
  !! Read an attribute

#ifdef USE_Real64
  PROCEDURE, PRIVATE, PASS(Obj) :: &
    obj_WriteAttribute_s0, obj_WriteAttribute_s1, &
    obj_ReadAttribute_s0, obj_ReadAttribute_s1
  !! Real32 attributes (only when DFP is Real64)
  GENERIC, PUBLIC :: WriteAttribute => &
    obj_WriteAttribute_s0, obj_WriteAttribute_s1
  GENERIC, PUBLIC :: ReadAttribute => &
    obj_ReadAttribute_s0, obj_ReadAttribute_s1
#endif

#ifndef USE_Int64
  PROCEDURE, PRIVATE, PASS(Obj) :: &
    obj_WriteAttribute_l0, obj_WriteAttribute_l1, &
    obj_ReadAttribute_l0, obj_ReadAttribute_l1
  !! Int64 attributes (only when I4B is Int32)
  GENERIC, PUBLIC :: WriteAttribute => &
    obj_WriteAttribute_l0, obj_WriteAttribute_l1
  GENERIC, PUBLIC :: ReadAttribute => &
    obj_ReadAttribute_l0, obj_ReadAttribute_l1
#endif

  PROCEDURE, PUBLIC, PASS(Obj) :: GetDataShape => obj_GetDataShape
  !! Get the shape of a dataset
  PROCEDURE, PUBLIC, PASS(Obj) :: GetDataType => obj_GetDataType
  !! Get the data type of a dataset
  PROCEDURE, PUBLIC, PASS(Obj) :: AttributeExists => obj_AttributeExists
  !! Returns true if an attribute exists
  PROCEDURE, PUBLIC, PASS(obj) :: GetExtent => obj_GetExtent
  !! Size of the last dimension of a dataset

  !@AppendMethods
  PROCEDURE, PRIVATE, PASS(obj) :: obj_Append_d1, obj_Append_d2, &
    obj_Append_n1, obj_Append_n2, obj_Append_u1
  GENERIC, PUBLIC :: Append => obj_Append_d1, obj_Append_d2, obj_Append_n1, &
    obj_Append_n2, obj_Append_u1
  !! Append values to an extendable dataset along the last dimension
  PROCEDURE, PRIVATE, PASS(obj) :: AppendColumn1 => obj_AppendColumn1
  !! Append one column of real values
  PROCEDURE, PRIVATE, PASS(obj) :: AppendColumn2 => obj_AppendColumn2
  !! Append one column of integer values
  GENERIC, PUBLIC :: AppendColumn => AppendColumn1, AppendColumn2
  !! Append a rank-1 array as one column of a rank-2 extendable dataset

  !@ReadSlabMethods
  PROCEDURE, PRIVATE, PASS(obj) :: &
    obj_ReadSlab_d1, obj_ReadSlab_d2, obj_ReadSlab_n1, &
    obj_ReadSlab_n2, obj_ReadSlab_u1
  GENERIC, PUBLIC :: ReadSlab => &
    obj_readslab_d1, obj_readslab_d2, obj_readslab_n1, &
    obj_readslab_n2, obj_readslab_u1
  !! Read a slab along the last dimension (vals is reallocated)
  PROCEDURE, PRIVATE, PASS(obj) :: &
    obj_ReadSlab_d1_, obj_ReadSlab_d2_, obj_ReadSlab_n1_, &
    obj_ReadSlab_n2_, obj_ReadSlab_u1_
  GENERIC, PUBLIC :: ReadSlab_ => &
    obj_ReadSlab_d1_, obj_ReadSlab_d2_, obj_ReadSlab_n1_, &
    obj_ReadSlab_n2_, obj_ReadSlab_u1_
  !! Read a slab along the last dimension into a buffer (no allocation)

END TYPE HDF5File_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Pointer to an HDF5 file object
!
! Holds a pointer to an `HDF5File_` object.
! Use it to build arrays of file pointers, which Fortran does not allow
! directly.
!
! Component:
!
! - `ptr`: pointer to the file object. It is null by default.

TYPE :: HDF5FilePointer_
  CLASS(HDF5File_), POINTER :: ptr => NULL()
  !! pointer to the HDF5 file object
END TYPE HDF5FilePointer_

!----------------------------------------------------------------------------
!                                              IsInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Returns true if the HDF5 file object is initiated
!
! Returns true if `obj` is initiated.
!
! `Initiate` makes the object initiated. `Deallocate` resets it.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `obj` is initiated
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/IsInitiated_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_Deallocate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(HDF5File_), INTENT(IN) :: obj
    !! HDF5 file object
    LOGICAL(LGT) :: ans
    !! true if obj is initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Open
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Open the HDF5 file
!
! Opens the file that `Initiate` set up.
! Nothing happens if `obj` is not initiated.
!
! The access depends on the mode given to `Initiate`.
!
! - `NEW`: creates the file. An existing file of the same name is
!   truncated. The file uses the format version set by `libverLow`.
! - `WRITE` or `OVERWRITE`: opens the file with read and write access.
! - `READ`: opens the file with read-only access.
!
! After `Open` creates a file in mode `NEW`, the object is no longer new.
! A second `Open`, after `Close`, does not truncate the file again.
!
! @note
! `Open` sets the open status only if it succeeds. Check `IsOpen` after
! the call.
! @endnote
!
! @note
! With the default `libverLow` of 110, a new file needs HDF5 1.10 or
! newer to be read.
! @endnote
!
! Changes:
!   - 2026-10-26: the open status is set only on success
!   - 2026-10-26: a new file uses the format version `libverLow`
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Open_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_Close]]

INTERFACE
  MODULE SUBROUTINE obj_Open(obj)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
  END SUBROUTINE obj_Open
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Close
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Close the HDF5 file
!
! Closes the file.
! Nothing happens if the file is not open.
!
! `obj` stays initiated, so you can open the file again with `Open`.
!
! @warning
! The close fails while a dataset, group or attribute of the file is
! still open. Then the file stays open and `IsOpen` stays true. In debug
! mode, `Close` also raises an error.
! @endwarning
!
! Changes:
!   - 2026-10-26: the open status is kept when H5Fclose fails
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Close_test_1.F90)
!
! See also: [[obj_Open]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Close(obj)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
  END SUBROUTINE obj_Close
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Delete
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Delete the HDF5 file from disk
!
! Deletes the file from disk.
! Nothing happens if `obj` is not initiated.
!
! `obj` stays initiated, and its open status becomes false.
! Call `Deallocate` afterwards to reset it.
!
! @note
! Close the file before you call `Delete`.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Delete_test_1.F90)
!
! See also: [[obj_Deallocate]], [[obj_GetUnitNo]]

INTERFACE
  MODULE SUBROUTINE obj_Delete(obj)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
  END SUBROUTINE obj_Delete
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Initiate an HDF5 file object
!
! Sets the file name and the access mode of `obj`.
! It does not open the file. Call `Open` after `Initiate`.
!
! The `mode` is not case sensitive. These modes exist:
!
! - `NEW`: read and write access. `Open` creates the file and truncates an
!   existing file of the same name. Datasets can be overwritten. `Initiate`
!   creates the directory of `filename` if it does not exist.
! - `READ`: read access. The file must exist.
! - `WRITE`: write access. The file must exist. Existing datasets cannot be
!   overwritten unless you call `SetOverwriteStat(.TRUE.)`.
! - `OVERWRITE` or `READWRITE`: read and write access. The file must exist.
!   Datasets can be overwritten.
!
! The layout and compression of the datasets come from `chunkPolicy`.
! Without it, the default `HDF5ChunkPolicy_` values apply.
!
! `zlibOpt` replaces `chunkPolicy%deflateLevel`. Use -1 for no compression.
! It is kept for compatibility.
!
! `libverLow` is the lower bound of the file format version. It applies
! only when `Open` creates a file in mode `NEW`. Allowed values are 18, 110
! (default), 112, 114 and 200. The value 0 leaves the choice to the HDF5
! library. Existing files keep their format.
!
! A dataset with less than `compactBytes` bytes is stored in its object
! header, which makes it fast to read. The default is 4096. The value must
! not exceed 64000. Chunked datasets are never stored this way.
!
! @note
! `Initiate` raises an error in debug mode if `obj` is already
! initiated. It also raises an error if `mode` is unknown. In modes `READ`,
! `WRITE` and `OVERWRITE` it does the same if the file does not exist.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Initiate_test_1.F90)
!   mode `NEW`
! - [test 2](|classes|HDF5File/examples/Initiate_test_2.F90)
!   modes `READ`, `WRITE` and `OVERWRITE`
!
! See also: [[obj_Open]], [[obj_Deallocate]], [[obj_SetOverwriteStat]],
!   [[obj_IsCompressed]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(Obj, filename, mode, zlibOpt, &
                                 chunkPolicy, libverLow, compactBytes)
    CLASS(HDF5File_), INTENT(INOUT) :: Obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: filename
    !! path of the file on the file system
    CHARACTER(LEN=*), INTENT(IN) :: mode
    !! access mode: 'NEW', 'READ', 'WRITE' or 'OVERWRITE'.
    !! 'READ', 'WRITE' and 'OVERWRITE' need an existing file.
    !! 'WRITE' does not allow overwriting datasets.
    !! 'NEW' creates the file and truncates an existing one.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: zlibOpt
    !! gzip compression level [0-9], -1 for no compression;
    !! replaces `chunkPolicy%deflateLevel`
    TYPE(HDF5ChunkPolicy_), INTENT(IN), OPTIONAL :: chunkPolicy
    !! layout and compression settings; default values if absent
    INTEGER(I4B), INTENT(IN), OPTIONAL :: libverLow
    !! lower bound of the file format version of a new file.
    !! Allowed values are 0 (library default), 18, 110 (default), 112,
    !! 114 and 200.
    INTEGER(INT64), INTENT(IN), OPTIONAL :: compactBytes
    !! datasets with less data use the compact layout; default 4096
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 clear
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Deallocate the HDF5 file object
!
! Closes the file and resets `obj` to its default state.
! Nothing happens if `obj` is not initiated.
!
! 1. Close the file, even when `delete` is true.
! 2. If `delete` is true, delete the file from disk.
! 3. Reset `obj`. After this, `IsInitiated` returns false.
!
! The HDF5 library is shut down when no other HDF5 file object is
! initiated.
!
! Changes:
!   - 2026-10-26: close the file before deleting it
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Close]], [[obj_Delete]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj, Delete)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: Delete
    !! if true, the file is deleted from disk; default is `.FALSE.`
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          setOverwriteStat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Set whether datasets in the file can be overwritten
!
! Allows or forbids overwriting of existing datasets and attributes.
!
! If `bool` is true, `Write` replaces an existing dataset. Also,
! `WriteAttribute` replaces an existing attribute.
!
! If `bool` is false, writing an existing dataset or attribute is an error.
!
! `Initiate` sets the status to true in modes `NEW` and `OVERWRITE`. It
! leaves the status false in modes `READ` and `WRITE`.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/SetOverwriteStat_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetOverwriteStat(obj, bool)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    LOGICAL(LGT), INTENT(IN) :: bool
    !! true to allow overwriting datasets and attributes
  END SUBROUTINE obj_SetOverwriteStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 getUnitNo
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Get the unit number of the HDF5 file
!
! Returns the Fortran unit number of the file.
!
! `Initiate` assigns a free unit number, 99 or lower. Only `Delete` uses
! it, because the HDF5 library does not use Fortran units.
!
! The unit number is -1 if the object is not initiated.
!
! Returns:
!   ans : INTEGER(I4B) - unit number
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/GetUnitNo_test_1.F90)
!
! See also: [[obj_Delete]]

INTERFACE
  MODULE PURE FUNCTION obj_GetUnitNo(obj) RESULT(ans)
    CLASS(HDF5File_), INTENT(IN) :: obj
    !! HDF5 file object
    INTEGER(I4B) :: ans
    !! unit number, -1 if not initiated
  END FUNCTION obj_GetUnitNo
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 isNew
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Returns true if the HDF5 file is new
!
! Returns true if the file is new.
!
! A file initiated with mode `NEW` is new until `Open` creates it.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the file is new
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/IsNew_test_1.F90)
!
! See also: [[obj_SetNewStat]]

INTERFACE
  MODULE PURE FUNCTION obj_IsNew(obj) RESULT(ans)
    CLASS(HDF5File_), INTENT(IN) :: obj
    !! HDF5 file object
    LOGICAL(LGT) :: ans
    !! true if the file is new
  END FUNCTION obj_IsNew
END INTERFACE

!----------------------------------------------------------------------------
!                                               SetNewStat@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Set whether the HDF5 file is new
!
! Sets the new status of the file to `bool`.
!
! If the new status is true, `Open` creates the file. It truncates an
! existing file with the same name.
!
! `Initiate` sets the new status to true for mode `NEW`. `Open` sets it
! to false after it creates the file.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/SetNewStat_test_1.F90)
!
! See also: [[obj_IsNew]], [[obj_Open]]

INTERFACE
  MODULE SUBROUTINE obj_SetNewStat(obj, bool)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    LOGICAL(LGT), INTENT(IN) :: bool
    !! true if the file is new
  END SUBROUTINE obj_SetNewStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       ls
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: List the contents of a group
!
! Returns the names of the objects in the group `path`. Both groups and
! datasets are listed, in increasing alphabetical order.
!
! The routine deallocates `objs` first. If `path` is not a group, `objs`
! stays unallocated.
!
! In DEBUG mode, an error is raised if the object is not initiated or the
! file is not open.
!
! Changes:
!   - 2026-10-26: read the names in native order and sort them once
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Ls_test_1.F90)
! - [test 2](|classes|HDF5File/examples/Ls_test_2.F90)
!   with many names, to check the order
!
! See also: [[obj_Ngrp]], [[obj_IsGroup]]

INTERFACE
  MODULE SUBROUTINE obj_Ls(obj, path, objs)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path of the group
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: objs(:)
    !! names of the objects in the group
  END SUBROUTINE obj_Ls
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     mkdir
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Create a group in the HDF5 file
!
! Creates the group `path`. It creates missing parent groups first.
!
! If the group exists, the routine does nothing. This holds in every
! access mode, including `WRITE`.
!
! In DEBUG mode, an error is raised in these cases:
!
! - the object is not initiated;
! - the file is not open;
! - the file does not have write access.
!
! Changes:
!   - 2026-10-26: an existing group is not an error in any mode
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Mkdir_test_1.F90)
! - [test 2](|classes|HDF5File/examples/Mkdir_test_2.F90)
!   in mode `WRITE`, with an existing group
!
! See also: [[obj_Mkalldir]], [[obj_IsGroup]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE obj_Mkdir(obj, path)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path of the group to create
  END SUBROUTINE obj_Mkdir
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 mkalldir
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Create a group and all its parent groups
!
! Creates the group `path` and every missing parent group of it.
! Groups that exist already are not changed.
!
! The path starts at the root group. The leading slash is optional, so
! `a/b` and `/a/b` name the same group.
!
! In DEBUG mode, an error is raised in these cases:
!
! - the object is not initiated;
! - the file is not open;
! - the file does not have write access.
!
! Changes:
!   - 2026-12-15: Creates the first group of a path without a leading
!     slash
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Mkalldir_test_1.F90)
! - [test 2](|classes|HDF5File/examples/Mkalldir_test_2.F90)
!   with paths without a leading slash
!
! See also: [[obj_Mkdir]]

INTERFACE
  MODULE SUBROUTINE obj_Mkalldir(obj, path)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path of the group to create
  END SUBROUTINE obj_Mkalldir
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 ngrp
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Get the number of objects in a group
!
! Returns the number of objects in the group `path`. Both groups and
! datasets are counted.
!
! The count covers only the direct members of the group. Members of
! subgroups are not counted.
!
! In DEBUG mode, an error is raised if the object is not initiated or the
! file is not open.
!
! Returns:
!   ans : INTEGER(I4B) - number of objects in the group
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Ngrp_test_1.F90)
!
! See also: [[obj_Ls]]

INTERFACE
  MODULE FUNCTION obj_Ngrp(obj, path) RESULT(Ans)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path of the group
    INTEGER(I4B) :: Ans
    !! number of objects in the group
  END FUNCTION obj_Ngrp
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 isGroup
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-08
! summary: Returns true if a path is a group
!
! Returns true if `path` exists and is a group.
!
! The function returns false if `path` is a dataset or does not exist. It
! also returns false if the object is not initiated or the file is not
! open.
!
! The function follows soft links. It returns false for a link whose
! target does not exist.
!
! Changes:
!   - 2026-12-15: a link without a target gives false, not an error
!
! Returns:
!   ans : LOGICAL(LGT) - true if path is a group
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/IsGroup_test_1.F90)
! - [test 2](|classes|HDF5File/examples/IsGroup_test_2.F90)
!   with soft links
!
! See also: [[obj_PathExists]]

INTERFACE
  MODULE FUNCTION obj_IsGroup(obj, path) RESULT(Ans)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path in the file
    LOGICAL(LGT) :: Ans
    !! true if path is a group
  END FUNCTION obj_IsGroup
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 pathExists
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-09
! summary: Returns true if a path exists in the HDF5 file
!
! Returns true if `path` exists in the file. The path can be a group or a
! dataset.
!
! The routine checks every part of `path`. A path with a missing parent
! group does not exist.
!
! The root group `"/"` always exists. Empty parts, such as the one in a
! double slash, are skipped.
!
! The function returns false if the object is not initiated or the file is
! not open.
!
! Changes:
!   - 2026-10-26: the root group "/" exists; empty segments are skipped
!
! Returns:
!   ans : LOGICAL(LGT) - true if path exists
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/PathExists_test_1.F90)
!
! See also: [[obj_IsGroup]]

INTERFACE
  MODULE FUNCTION obj_PathExists(obj, path) RESULT(Ans)
    CLASS(HDF5File_), INTENT(IN) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path in the file
    LOGICAL(LGT) :: Ans
    !! true if path exists
  END FUNCTION obj_PathExists
END INTERFACE

!----------------------------------------------------------------------------
!                                                             CreateHardLink
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-09
! summary: Create a hard link to an object
!
! Creates `link_path` as a second name of the object at `source_path`.
! Both names then refer to the same object.
!
! Give both paths from the root of the file, such as `"/data"`. The
! object at `source_path` must exist. Nothing may exist at `link_path`.
!
! In DEBUG mode, an error is raised if one of these two conditions fails.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/CreateHardLink_test_1.F90)
!
! See also: [[obj_PathExists]]

INTERFACE
  MODULE SUBROUTINE obj_CreateHardLink(obj, source_path, link_path)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: source_path
    !! path of the existing object
    CHARACTER(LEN=*), INTENT(IN) :: link_path
    !! path of the new link
  END SUBROUTINE obj_CreateHardLink
END INTERFACE

!----------------------------------------------------------------------------
!                                                             getChunkSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-09
! summary: Get the chunk size of a dataset
!
! Returns the chunk dimensions of the dataset `path`.
!
! A dataset is chunked only if the file uses compression and the dataset
! is large enough. See [[HDF5ChunkPolicy_]] and [[obj_Initiate]].
! If the dataset is not chunked, `cdims` is returned unallocated.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or `path` does not exist.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/GetChunkSize_test_1.F90)
!
! See also: [[obj_IsCompressed]], [[compute_chunk_size]]

INTERFACE
  MODULE SUBROUTINE obj_GetChunkSize(obj, path, cdims)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path of the dataset
    INTEGER(HSIZE_T), ALLOCATABLE, INTENT(OUT) :: cdims(:)
    !! chunk dimensions; unallocated if the dataset is not chunked
  END SUBROUTINE obj_GetChunkSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                             isCompressed
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Returns true if the file or a dataset uses compression
!
! Returns true if the file or a dataset uses compression.
!
! - If `path` is absent, it returns true if the file writes its datasets
!   with compression. This is the case when `chunkPolicy%deflateLevel` is
!   0 or more, which is the default.
! - If `path` is present, it returns true if the dataset has a deflate,
!   szip or nbit filter. The dataset must exist.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or `path` does not exist.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if compression is used
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/IsCompressed_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetChunkSize]]

INTERFACE
  MODULE FUNCTION obj_IsCompressed(obj, path) RESULT(Ans)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: path
    !! path of a dataset in the file, which must exist
    LOGICAL(LGT) :: Ans
    !! true if compression is used
  END FUNCTION obj_IsCompressed
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 PreWrite
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Prepare a dataset for writing
!
! Prepares a dataset for writing. All `Write` routines call it first.
! Call [[postWrite]] after the data is written to close what it opens.
!
! The routine does these steps.
!
! 1. It creates the dataspaces and the dataset creation property list.
! 2. It creates the missing parent groups of `path`.
! 3. It creates the dataset. If the dataset exists and overwriting is
!    allowed, it opens the dataset instead.
!
! The layout of a new dataset depends on its size and on the file.
!
! - If the file uses compression and the data has at least
!   `chunkPolicy%minBytes` bytes, the dataset is chunked.
!   The chunk size comes from [[compute_chunk_size]].
!   The deflate filter is set.
!   The shuffle filter is also set if `chunkPolicy%shuffle` is true and an
!   element has more than one byte.
! - Otherwise, a dataset with less than `compactBytes` bytes uses the
!   compact layout, which keeps the data in the object header.
! - Otherwise, the dataset is contiguous.
!
! An existing dataset is written in place.
! It must have the shape `gdims` of the new data.
! If the shape differs, the routine closes the dataset, sets `ERROR` to -1
! and writes nothing.
! Use `Append` for data that grows.
!
! `ERROR` is 0 on success.
! Otherwise, it is the status of the first call that failed.
! Steps that need the dataset are then skipped.
! The ids that are not created are set to -1.
! This way [[postWrite]] closes only valid ids.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! An error is also raised if an existing dataset has a smaller data type
! than the new data.
! @endnote
!
! Changes:
!   - 2026-10-26: error keeps the first failure; ids not created are -1
!   - 2026-10-26: compact layout for datasets below `compactBytes`
!   - 2026-10-26: an existing dataset must have the shape of the new data
!
! See also: [[postWrite]], [[compute_chunk_size]]

INTERFACE
  MODULE SUBROUTINE preWrite(obj, RANK, gdims, ldims, path, mem, dset_id, &
                             dspace_id, gspace_id, plist_id, ERROR, &
                             cnt, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    INTEGER, INTENT(IN) :: RANK
    !! rank of the dataset
    INTEGER(HSIZE_T), INTENT(IN) :: gdims(:)
    !! global dataspace dimensions, i.e. shape
    INTEGER(HSIZE_T), INTENT(IN) :: ldims(:)
    !! local dataspace dimensions
    CHARACTER(*), INTENT(IN) :: path
    !! path of the dataset
    INTEGER(HID_T), INTENT(IN) :: mem
    !! HDF5 memory data type of the data
    INTEGER(HID_T), INTENT(OUT) :: dset_id
    !! dataset id
    INTEGER(HID_T), INTENT(OUT) :: dspace_id
    !! local dataspace id
    INTEGER(HID_T), INTENT(OUT) :: gspace_id
    !! global dataspace id
    INTEGER(HID_T), INTENT(OUT) :: plist_id
    !! property list id of the write operation
    INTEGER(I4B), INTENT(OUT) :: ERROR
    !! error flag, zero on success
    INTEGER(HSIZE_T), INTENT(IN) :: cnt(:)
    !! number of entries to write; not used at present
    INTEGER(HSSIZE_T), INTENT(IN) :: offset(:)
    !! offset in the dataset; not used at present
  END SUBROUTINE preWrite
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 ChunkSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-08-08
! summary: Compute the chunk size of a compressed dataset
!
! Computes the chunk dimensions `cdims` of a compressed dataset.
! The chunk size controls the memory that the HDF5 library uses for
! compression. See the HDF5 chunking guide at
! https://support.hdfgroup.org/HDF5/doc/Advanced/Chunking/index.html
!
! The chunk starts as the whole dataset.
! Let `target` be `policy%targetBytes` divided by the size of one element.
! While the chunk holds more than `target` entries, the routine cuts the
! last dimension that is larger than 1.
!
! 1. If the other dimensions already hold `target` entries, the dimension
!    becomes 1.
! 2. Otherwise, the dimension becomes `c`, the largest size that fits
!    `target`.
!
! The first dimension is cut last.
! A chunk holds whole columns when a column is smaller than `targetBytes`.
! Every chunk dimension is at least 1.
!
! HDF5 stores whole chunks.
! So the last chunk along a dimension is padded when the dimension is not a
! multiple of the chunk size.
! The cut size depends on `policy%chunkMethod`.
!
! - With 2 (max), the cut dimension becomes `c`.
! - With 1 (uniform, the default), the number of chunks along the cut
!   dimension is `CEILING(n / c)`, where `n` is the dimension.
!   The chunks have equal size, and the padding is less than one entry per
!   chunk.
!
! For example, with `targetBytes = 1 MiB` and `Real64` data, a chunk holds
! 131072 entries:
!
! | Dataset | uniform | max |
! | --- | --- | --- |
! | 1000 x 1000 | 1000 x 125 | 1000 x 131 |
! | 200000 x 200 | 100000 x 1 | 131072 x 1 |
!
! Changes:
!   - 2026-10-26: limit the total size of the chunk to `targetBytes`
!   - 2026-10-26: `chunkMethod` 1 (uniform) and 2 (max); policy argument
!
! See also: [[preWrite]]

INTERFACE
  MODULE SUBROUTINE compute_chunk_size(mem, gdims, policy, cdims)
    INTEGER(HID_T), INTENT(IN) :: mem
    !! HDF5 data type of the dataset
    INTEGER(HSIZE_T), INTENT(IN) :: gdims(:)
    !! global dimensions of the dataset
    TYPE(HDF5ChunkPolicy_), INTENT(IN) :: policy
    !! chunk policy; `targetBytes` and `chunkMethod` are used
    INTEGER(HSIZE_T), INTENT(OUT) :: cdims(:)
    !! chunk dimensions to use
  END SUBROUTINE compute_chunk_size
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 postwrite
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Close the objects opened by preWrite
!
! Closes the dataset, the two dataspaces and the property list that
! [[preWrite]] opened.
!
! Ids equal to -1 are skipped.
! Each closed id is set to -1.
! `ERROR` is not changed.
!
! @note
! In DEBUG mode an error is raised if `ERROR` is not zero, that is, if the
! write failed.
! An error is also raised if an object cannot be closed.
! @endnote
!
! Changes:
!   - 2026-10-26: close only valid ids; error is not changed
!
! See also: [[preWrite]]

INTERFACE
  MODULE SUBROUTINE postWrite(obj, ERROR, dset_id, dspace_id, gspace_id, &
                              plist_id)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    INTEGER(I4B), INTENT(INOUT) :: ERROR
    !! error flag of the write operation
    INTEGER(HID_T), INTENT(INOUT) :: dset_id
    !! dataset id
    INTEGER(HID_T), INTENT(INOUT) :: dspace_id
    !! local dataspace id
    INTEGER(HID_T), INTENT(INOUT) :: gspace_id
    !! global dataspace id
    INTEGER(HID_T), INTENT(INOUT) :: plist_id
    !! property list id
  END SUBROUTINE postWrite
END INTERFACE

!----------------------------------------------------------------------------
!                                                               BoolEnumType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: HDF5 type of logical data
!
! Creates the HDF5 type used to store logical data.
! It is an enum `{FALSE=0, TRUE=1}` on an 8-bit integer.
! The `h5py` package uses the same type and reads such data as `bool`.
!
! Older versions stored logical data as the characters `T` and `F`.
! `Read` and `ReadAttribute` accept both forms.
!
! @note
! The caller closes the new type with `H5Tclose`.
! @endnote
!
! See also: [[obj_Write_b1]], [[obj_Read_b1]]

INTERFACE
  MODULE SUBROUTINE BoolEnumType(enum_id)
    INTEGER(HID_T), INTENT(OUT) :: enum_id
    !! id of the new enum type
  END SUBROUTINE BoolEnumType
END INTERFACE

!----------------------------------------------------------------------------
!                                                                BoolMemType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Memory type to read logical data as 8-bit values
!
! Returns the HDF5 memory type to use when reading logical data.
! The data is read as 8-bit values.
!
! `dtype` is the type of the logical dataset or attribute in the file.
! It can be one of these:
!
! - the enum `{FALSE, TRUE}`, written by this version
! - the characters `T` and `F`, written by older versions
! - an integer, written by other tools
!
! If `dtype` has one byte, `memtype` is `dtype`.
! The bytes are read as they are.
! Otherwise, `memtype` is the native 8-bit integer type.
! HDF5 converts the data to this type.
!
! `isChar` is true if the data are characters.
! Pass the values read to [[BoolValue]] to get logical values.
!
! @note
! The caller closes `dtype`.
! @endnote
!
! See also: [[BoolValue]], [[BoolEnumType]]

INTERFACE
  MODULE SUBROUTINE BoolMemType(dtype, memtype, isChar)
    INTEGER(HID_T), INTENT(IN) :: dtype
    !! type of the data in the file
    INTEGER(HID_T), INTENT(OUT) :: memtype
    !! type to read the data into 8-bit integers
    LOGICAL(LGT), INTENT(OUT) :: isChar
    !! true if the data are the characters 'T'/'F'
  END SUBROUTINE BoolMemType
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  BoolValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Logical value of an 8-bit value read by BoolMemType
!
! Converts an 8-bit value read from the file into a logical value.
! The function is elemental, so `b` can be an array.
!
! If `isChar` is true, the result is true when `b` is the character `T`.
! Otherwise, the result is true when `b` is not 0.
!
! See also: [[BoolMemType]]

INTERFACE
  MODULE ELEMENTAL FUNCTION BoolValue(b, isChar) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: b
    !! 8-bit value read from the file
    LOGICAL(LGT), INTENT(IN) :: isChar
    !! true if the values are the characters 'T'/'F'
    LOGICAL(LGT) :: ans
    !! logical value
  END FUNCTION BoolValue
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a scalar of Real64
!
! Writes a scalar of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! The old dataset must also be a scalar.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Write_test_1.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read_d0]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d0(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals
    !! a scalar of `Real64` to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is 1; no effect on a scalar
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-1 array of Real64
!
! Writes a rank-1 array of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Write_test_1.F90)
!
! See also: [[obj_Write_d0]], [[obj_Read_d1]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d1(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals(:)
    !! a rank-1 array of `Real64` to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-2 array of Real64
!
! Writes a rank-2 array of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Write_test_1.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read_d2]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d2(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals(:, :)
    !! a rank-2 array of Real64 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(2)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(2)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(2)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-3 array of Real64
!
! Writes a rank-3 array of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Write_test_1.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read_d3]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d3(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals(:, :, :)
    !! a rank-3 array of Real64 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(3)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(3)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(3)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-4 array of Real64
!
! Writes a rank-4 array of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read_d4]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d4(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals(:, :, :, :)
    !! a rank-4 array of Real64 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(4)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(4)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(4)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-5 array of Real64
!
! Writes a rank-5 array of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read_d5]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d5(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals(:, :, :, :, :)
    !! a rank-5 array of Real64 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(5)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(5)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(5)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-6 array of Real64
!
! Writes a rank-6 array of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read_d6]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d6(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals(:, :, :, :, :, :)
    !! a rank-6 array of Real64 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(6)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(6)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(6)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-7 array of Real64
!
! Writes a rank-7 array of `Real64` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read_d7]]

INTERFACE
  MODULE SUBROUTINE obj_Write_d7(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(IN) :: vals(:, :, :, :, :, :, :)
    !! a rank-7 array of Real64 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(7)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(7)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(7)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_d7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a scalar of Real32
!
! Writes a scalar of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! The old dataset must also be a scalar.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Write_test_2.F90)
!
! See also: [[obj_Write_s1]], [[obj_Read_s0]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s0(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals
    !! a scalar of `Real32` to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is 1; no effect on a scalar
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a rank-1 array of Real32
!
! Writes a rank-1 array of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Write_test_2.F90)
!
! See also: [[obj_Write_s0]], [[obj_Read_s1]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s1(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals(:)
    !! a rank-1 array of Real32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a rank-2 array of Real32
!
! Writes a rank-2 array of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Write_test_2.F90)
!
! See also: [[obj_Write_s1]], [[obj_Read_s2]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s2(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals(:, :)
    !! a rank-2 array of Real32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(2)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(2)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(2)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a rank-3 array of Real32
!
! Writes a rank-3 array of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Write_s1]], [[obj_Read_s3]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s3(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals(:, :, :)
    !! a rank-3 array of Real32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(3)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(3)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(3)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a rank-4 array of Real32
!
! Writes a rank-4 array of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_s1]], [[obj_Read_s4]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s4(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals(:, :, :, :)
    !! a rank-4 array of Real32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(4)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(4)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(4)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a rank-5 array of Real32
!
! Writes a rank-5 array of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_s1]], [[obj_Read_s5]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s5(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals(:, :, :, :, :)
    !! a rank-5 array of Real32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(5)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(5)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(5)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a rank-6 array of Real32
!
! Writes a rank-6 array of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_s1]], [[obj_Read_s6]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s6(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals(:, :, :, :, :, :)
    !! a rank-6 array of Real32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(6)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(6)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(6)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a rank-7 array of Real32
!
! Writes a rank-7 array of `Real32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_s1]], [[obj_Read_s7]]

INTERFACE
  MODULE SUBROUTINE obj_Write_s7(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(IN) :: vals(:, :, :, :, :, :, :)
    !! a rank-7 array of Real32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(7)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(7)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(7)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_s7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a scalar of logical
!
! Writes a scalar of logical type to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! The old dataset must also be a scalar.
!
! The file stores a logical value as an HDF5 enum with `FALSE=0` and
! `TRUE=1`, on an 8-bit integer.
! The Python package h5py reads it as `bool`.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Write_test_4.F90)
!
! See also: [[obj_Write_b1]], [[obj_Read_b0]]

INTERFACE
  MODULE SUBROUTINE obj_Write_b0(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(IN) :: vals
    !! a scalar of logical type to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is 1; no effect on a scalar
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_b0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-1 array of logical
!
! Writes a rank-1 array of logical type to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! The file stores a logical value as an HDF5 enum with `FALSE=0` and
! `TRUE=1`, on an 8-bit integer.
! The Python package h5py reads it as `bool`.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Write_test_4.F90)
! - [test 10](|classes|HDF5File/examples/Write_test_10.F90)
!   with a large array
!
! See also: [[obj_Write_b0]], [[obj_Read_b1]]

INTERFACE
  MODULE SUBROUTINE obj_Write_b1(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(IN) :: vals(:)
    !! a rank-1 array of logical to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_b1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-2 array of logical
!
! Writes a rank-2 array of logical type to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! The file stores a logical value as an HDF5 enum with `FALSE=0` and
! `TRUE=1`, on an 8-bit integer.
! The Python package h5py reads it as `bool`.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Write_test_4.F90)
!
! See also: [[obj_Write_b1]], [[obj_Read_b2]]

INTERFACE
  MODULE SUBROUTINE obj_Write_b2(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(IN) :: vals(:, :)
    !! a rank-2 array of logical to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(2)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(2)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(2)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_b2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-3 array of logical
!
! Writes a rank-3 array of logical type to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! The file stores a logical value as an HDF5 enum with `FALSE=0` and
! `TRUE=1`, on an 8-bit integer.
! The Python package h5py reads it as `bool`.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_b1]], [[obj_Read_b3]]

INTERFACE
  MODULE SUBROUTINE obj_Write_b3(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(IN) :: vals(:, :, :)
    !! a rank-3 array of logical to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(3)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(3)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(3)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_b3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a scalar of Int32
!
! Writes a scalar of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! The old dataset must also be a scalar.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Write_test_3.F90)
!
! See also: [[obj_Write_n1]], [[obj_Read_n0]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n0(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals
    !! a scalar of `Int32` to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is 1; no effect on a scalar
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-1 array of Int32
!
! Writes a rank-1 array of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Write_test_3.F90)
!
! See also: [[obj_Write_n0]], [[obj_Read_n1]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n1(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals(:)
    !! a rank-1 array of Int32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-2 array of Int32
!
! Writes a rank-2 array of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Write_test_3.F90)
!
! See also: [[obj_Write_n1]], [[obj_Read_n2]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n2(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals(:, :)
    !! a rank-2 array of Int32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(2)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(2)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(2)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-3 array of Int32
!
! Writes a rank-3 array of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Write_n1]], [[obj_Read_n3]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n3(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals(:, :, :)
    !! a rank-3 array of Int32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(3)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(3)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(3)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-4 array of Int32
!
! Writes a rank-4 array of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_n1]], [[obj_Read_n4]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n4(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals(:, :, :, :)
    !! a rank-4 array of Int32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(4)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(4)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(4)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-5 array of Int32
!
! Writes a rank-5 array of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_n1]], [[obj_Read_n5]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n5(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals(:, :, :, :, :)
    !! a rank-5 array of Int32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(5)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(5)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(5)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-6 array of Int32
!
! Writes a rank-6 array of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_n1]], [[obj_Read_n6]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n6(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals(:, :, :, :, :, :)
    !! a rank-6 array of Int32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(6)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(6)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(6)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-7 array of Int32
!
! Writes a rank-7 array of `Int32` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! See also: [[obj_Write_n1]], [[obj_Read_n7]]

INTERFACE
  MODULE SUBROUTINE obj_Write_n7(obj, dsetname, vals, gdims_in, &
                                 cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(INT32), INTENT(IN) :: vals(:, :, :, :, :, :, :)
    !! a rank-7 array of Int32 to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(7)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(7)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(7)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_n7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a scalar of String
!
! Writes a scalar `String` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Missing parent groups of `dsetname` are created.
!
! The string is stored without its trailing blanks.
! An empty string is stored as one NUL character.
! `Read` returns it as an empty string.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
! - [test 8](|classes|HDF5File/examples/Write_test_8.F90)
!   with an empty string
!
! See also: [[obj_Write_st1_helper]], [[obj_Read_st0_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_st0(obj, dsetname, vals, gdims_in, &
                                  cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(IN) :: vals
    !! a scalar of String to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_st0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-1 array of String
!
! Writes a rank-1 array of `String` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Every string is stored with the length of the longest string in `vals`,
! without trailing blanks.
! Shorter strings are padded with NUL characters.
! The routine finds this length for you.
! Use [[obj_Write_st1]] to set it yourself.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! `cnt_in` and `offset_in` are not used.
! @endnote
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
! - [test 8](|classes|HDF5File/examples/Write_test_8.F90)
!   with empty strings
!
! See also: [[obj_Write_st1]], [[obj_Read_st1_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_st1_helper(obj, dsetname, vals, gdims_in, &
                                         cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(IN) :: vals(:)
    !! a rank-1 array of String to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_st1_helper
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-1 array of String
!
! Writes a rank-1 array of `String` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Every string is stored with the fixed length `length_max`.
! Shorter strings are padded with NUL characters.
! The length is at least 1.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! A string longer than `length_max` is cut to that length.
! [[obj_Write_st1_helper]] finds the longest length for you.
! @endnote
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
!   through [[obj_Write_st1_helper]]
!
! See also: [[obj_Write_st1_helper]], [[obj_Read_st1_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_st1(obj, dsetname, vals, length_max, &
                                  gdims_in, cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(IN) :: vals(:)
    !! a rank-1 array of String to write
    INTEGER(I4B), INTENT(IN) :: length_max
    !! length of the longest string in vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(1)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(1)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(1)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_st1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-2 array of String
!
! Writes a rank-2 array of `String` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Every string is stored with the length of the longest string in `vals`,
! without trailing blanks.
! Shorter strings are padded with NUL characters.
! The routine finds this length for you.
! Use [[obj_Write_st2]] to set it yourself.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! `cnt_in` and `offset_in` are not used.
! @endnote
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
!
! See also: [[obj_Write_st2]], [[obj_Read_st2_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_st2_helper(obj, dsetname, vals, gdims_in, &
                                         cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(IN) :: vals(:, :)
    !! a rank-2 array of String to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(2)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(2)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(2)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_st2_helper
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-2 array of String
!
! Writes a rank-2 array of `String` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Every string is stored with the fixed length `length_max`.
! Shorter strings are padded with NUL characters.
! Use [[obj_Write_st2_helper]] to let the routine find this length.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! `cnt_in` and `offset_in` are not used.
! @endnote
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
!
! See also: [[obj_Write_st1_helper]], [[obj_Write_st2_helper]],
!   [[obj_Read_st2_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_st2(obj, dsetname, vals, length_max, &
                                  gdims_in, cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(IN) :: vals(:, :)
    !! a rank-2 array of String to write
    INTEGER(I4B), INTENT(IN) :: length_max
    !! length of the longest string in vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(2)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(2)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(2)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_st2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-3 array of String
!
! Writes a rank-3 array of `String` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Every string is stored with the length of the longest string in `vals`,
! without trailing blanks.
! Shorter strings are padded with NUL characters.
! The routine finds this length for you.
! Use [[obj_Write_st3]] to set it yourself.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! `cnt_in` and `offset_in` are not used.
! @endnote
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 9](|classes|HDF5File/examples/Write_test_9.F90)
!
! See also: [[obj_Write_st1_helper]], [[obj_Write_st3]],
!   [[obj_Read_st3_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_st3_helper(obj, dsetname, vals, gdims_in, &
                                         cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(IN) :: vals(:, :, :)
    !! a rank-3 array of String to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(3)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(3)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(3)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_st3_helper
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Write a rank-3 array of String
!
! Writes a rank-3 array of `String` to the dataset `dsetname`.
! The call is `obj%Write`.
!
! Every string is stored with the fixed length `length_max`.
! Shorter strings are padded with NUL characters.
! Use [[obj_Write_st3_helper]] to let the routine find this length.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! `cnt_in` and `offset_in` are not used.
! @endnote
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 9](|classes|HDF5File/examples/Write_test_9.F90)
!
! See also: [[obj_Write_st1_helper]], [[obj_Write_st3_helper]],
!   [[obj_Read_st3_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_st3(obj, dsetname, vals, length_max, &
                                  gdims_in, cnt_in, offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(IN) :: vals(:, :, :)
    !! a rank-3 array of String to write
    INTEGER(I4B), INTENT(IN) :: length_max
    !! length of the longest string in vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in(3)
    !! global shape of the dataset, default is the shape of vals
    INTEGER(I4B), INTENT(IN), OPTIONAL :: cnt_in(3)
    !! number of entries to write; not used at present
    INTEGER(I4B), INTENT(IN), OPTIONAL :: offset_in(3)
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_st3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Write
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Write a character variable
!
! Writes a character variable to the dataset `dsetname`.
! The call is `obj%Write`.
!
! The variable is stored as a rank-1 array of single characters.
! You can read it back into a character variable or into a `String`.
!
! Missing parent groups of `dsetname` are created.
!
! If the dataset exists and overwriting is allowed, it is overwritten.
! The new data is written in place.
! It must have the same shape as the old data.
! Use `Append` for data that grows.
!
! @note
! `cnt_in` and `offset_in` are not used.
! @endnote
!
! @note
! In DEBUG mode an error is raised if `obj` is not initiated.
! An error is also raised if the file is not open or has no write access.
! @endnote
!
! Examples
!
! - [test 6](|classes|HDF5File/examples/Write_test_6.F90)
!
! See also: [[obj_Read_c1]], [[obj_Read_st0_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Write_c1(obj, dsetname, vals, gdims_in, cnt_in, &
                                 offset_in)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    CHARACTER(LEN=*), INTENT(IN) :: vals
    !! character variable to write
    INTEGER(I4B), INTENT(IN), OPTIONAL :: gdims_in
    !! number of characters to write, default is LEN(vals)
    INTEGER(I4B), DIMENSION(1), INTENT(IN), OPTIONAL :: cnt_in
    !! number of entries to write; not used at present
    INTEGER(I4B), DIMENSION(1), INTENT(IN), OPTIONAL :: offset_in
    !! offset of vals in the dataset; not used at present
  END SUBROUTINE obj_Write_c1
END INTERFACE

!----------------------------------------------------------------------------
!                                                             preRead
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Open a dataset for reading
!
! Opens the dataset `path` and gets its dimensions.
! Every Read routine calls it before reading.
! Call [[postRead]] afterwards to close what this routine opens.
!
! `dims` is 1 for a dataset of rank 0.
! `ERROR` is 0 on success and negative on failure.
! After a failure the later steps are skipped.
! An id that is not opened is set to -1.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or its rank
! is not `RANK`.
! For `RANK = 0` the dataset must have one entry, of any rank.
! Otherwise an error is raised and `ERROR` is negative.
! @endnote
!
! Changes:
!   - 2026-10-26: error keeps the first failure; ids not opened are -1
!   - 2026-12-15: `RANK = 0` checks the number of entries in DEBUG mode
!
! See also: [[postRead]]

INTERFACE
  MODULE SUBROUTINE preRead(obj, path, RANK, dset_id, dspace_id, &
                            dims, ERROR)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: RANK
    !! expected rank of the dataset
    INTEGER(HID_T), INTENT(INOUT) :: dset_id
    !! dataset id, -1 if the dataset is not opened
    INTEGER(HID_T), INTENT(INOUT) :: dspace_id
    !! dataspace id, -1 if the dataspace is not opened
    INTEGER(HSIZE_T), INTENT(INOUT) :: dims(:)
    !! dimensions of the dataset, size at least `RANK`
    INTEGER(I4B), INTENT(OUT) :: ERROR
    !! error flag, negative on failure
  END SUBROUTINE preRead
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetDataShape
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-08
! summary: Get the shape of a dataset
!
! Returns the shape of the dataset `dsetname`.
! The result has one entry per dimension.
! For a scalar dataset the result has size zero.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened.
! @endnote
!
! Returns:
!   dataShape : INTEGER(I4B), ALLOCATABLE - shape of the dataset
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/GetDataShape_test_1.F90)
!
! See also: [[obj_GetDataType]]

INTERFACE
  MODULE FUNCTION obj_GetDataShape(obj, dsetname) RESULT(dataShape)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE :: dataShape(:)
    !! shape of the dataset; size zero for a scalar
  END FUNCTION obj_GetDataShape
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetDataType
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-08
! summary: Get the data type of a dataset
!
! Returns a three-letter code for the data type of the dataset `dsetname`.
! The code gives the class of the data and its precision in bits.
!
! | Code  | Data type                                |
! | ----- | ---------------------------------------- |
! | `R32` | real, 32 bits                            |
! | `R64` | real, 64 bits                            |
! | `I08` | integer, 8 bits                          |
! | `I16` | integer, 16 bits                         |
! | `I32` | integer, 32 bits                         |
! | `I64` | integer, 64 bits                         |
! | `STR` | string                                   |
! | `BOL` | logical, stored as the enum FALSE, TRUE  |
! | `N/A` | real or integer of another precision     |
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or has another
! data class.
! @endnote
!
! Changes:
!   - 2026-10-26: the code gives the class and the precision
!
! Returns:
!   dataType : CHARACTER(3) - code of the data type
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/GetDataType_test_1.F90)
!
! See also: [[obj_GetDataShape]]

INTERFACE
  MODULE FUNCTION obj_GetDataType(obj, dsetname) RESULT(dataType)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    CHARACTER(LEN=3) :: dataType
    !! 'R32', 'R64', 'I08', 'I16', 'I32', 'I64', 'STR', 'BOL' or 'N/A'
  END FUNCTION obj_GetDataType
END INTERFACE

!----------------------------------------------------------------------------
!                                                            postRead
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-08
! summary: Close the objects opened by preRead
!
! Closes the dataset and the dataspace that [[preRead]] opened.
! Every Read routine calls it after reading.
!
! An id equal to -1 is skipped.
! `ERROR` is not changed.
!
! @note
! In DEBUG mode an error is raised if `ERROR` is not zero.
! If the dataset is compressed and has large chunks, a warning about
! memory use comes first.
! @endnote
!
! Changes:
!   - 2026-10-26: close only valid ids; error is not changed
!
! See also: [[preRead]]

INTERFACE
  MODULE SUBROUTINE postRead(obj, path, dset_id, dspace_id, ERROR)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: path
    !! path of the dataset
    INTEGER(HID_T), INTENT(INOUT) :: dset_id
    !! dataset id, set to -1 on return
    INTEGER(HID_T), INTENT(INOUT) :: dspace_id
    !! dataspace id, set to -1 on return
    INTEGER(I4B), INTENT(INOUT) :: ERROR
    !! error flag of the read operation, zero on success
  END SUBROUTINE postRead
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a scalar of Real64
!
! Reads a scalar of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened.
! The dataset must have one entry, otherwise an error is raised.
! @endnote
!
! Changes:
!   - 2026-12-15: Checks the number of entries in DEBUG mode
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Write_test_1.F90)
! - [test 3](|classes|HDF5File/examples/Read_test_3.F90)
!   reads datasets with one entry and with several entries
!
! See also: [[obj_Read_d1]], [[obj_Write_d0]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d0(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals
    !! a scalar of Real64 read from the dataset
  END SUBROUTINE obj_Read_d0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-1 array of Real64
!
! Reads a rank-1 array of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the size of the dataset.
! If `vals` is allocated with another size, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 1.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Read_test_1.F90)
!
! See also: [[obj_Write_d1]], [[obj_Read__d1]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d1(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! a rank-1 array of Real64 read from the dataset
  END SUBROUTINE obj_Read_d1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-1 array of Real64 without allocating vals
!
! Reads a rank-1 array of `REAL64` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:tsize)`. The rest of `vals` is not changed.
! `tsize` returns the size of the dataset.
! It is zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Read__test_1.F90)
!
! See also: [[obj_Read_d1]]

INTERFACE
  MODULE SUBROUTINE obj_Read__d1(obj, dsetname, vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals(:)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! size of data written in vals
  END SUBROUTINE obj_Read__d1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-2 array of Real64
!
! Reads a rank-2 array of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 2.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Read_test_1.F90)
!
! See also: [[obj_Read_d1]], [[obj_Write_d2]], [[obj_Read__d2]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d2(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! a rank-2 array of Real64 read from the dataset
  END SUBROUTINE obj_Read_d2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of Real64 without allocating vals
!
! Reads a rank-2 array of `REAL64` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:nrow, 1:ncol)`. The rest of `vals` is not
! changed.
! `nrow` and `ncol` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Read__test_1.F90)
!
! See also: [[obj_Read__d1]], [[obj_Read_d2]]

INTERFACE
  MODULE SUBROUTINE obj_Read__d2(obj, dsetname, vals, nrow, ncol)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals(:, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in vals
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in vals
  END SUBROUTINE obj_Read__d2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-3 array of Real64
!
! Reads a rank-3 array of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 3.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Write_test_1.F90)
!
! See also: [[obj_Read_d1]], [[obj_Write_d3]], [[obj_Read__d3]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d3(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :)
    !! a rank-3 array of Real64 read from the dataset
  END SUBROUTINE obj_Read_d3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of Real64 without allocating vals
!
! Reads a rank-3 array of `REAL64` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, 1:dim2, 1:dim3)`. The rest of `vals` is
! not changed.
! `dim1`, `dim2` and `dim3` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Read__test_1.F90)
!
! See also: [[obj_Read__d1]], [[obj_Read_d3]]

INTERFACE
  MODULE SUBROUTINE obj_Read__d3(obj, dsetname, vals, dim1, dim2, dim3)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals(:, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
  END SUBROUTINE obj_Read__d3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-4 array of Real64
!
! Reads a rank-4 array of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 4.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Read_d1]], [[obj_Write_d4]], [[obj_Read__d4]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d4(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :)
    !! a rank-4 array of Real64 read from the dataset
  END SUBROUTINE obj_Read_d4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-4 array of Real64 without allocating vals
!
! Reads a rank-4 array of `REAL64` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim4)`. The rest of `vals` is not
! changed.
! `dim1` to `dim4` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__d1]], [[obj_Read_d4]]

INTERFACE
  MODULE SUBROUTINE obj_Read__d4(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals(:, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
  END SUBROUTINE obj_Read__d4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-5 array of Real64
!
! Reads a rank-5 array of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 5.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Read_d1]], [[obj_Write_d5]], [[obj_Read__d5]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d5(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :)
    !! a rank-5 array of Real64 read from the dataset
  END SUBROUTINE obj_Read_d5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-5 array of Real64 without allocating vals
!
! Reads a rank-5 array of `REAL64` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim5)`. The rest of `vals` is not
! changed.
! `dim1` to `dim5` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__d1]], [[obj_Read_d5]]

INTERFACE
  MODULE SUBROUTINE obj_Read__d5(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals(:, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
  END SUBROUTINE obj_Read__d5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-6 array of Real64
!
! Reads a rank-6 array of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 6.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Read_d1]], [[obj_Write_d6]], [[obj_Read__d6]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d6(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :, :)
    !! a rank-6 array of Real64 read from the dataset
  END SUBROUTINE obj_Read_d6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-6 array of Real64 without allocating vals
!
! Reads a rank-6 array of `REAL64` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim6)`. The rest of `vals` is not
! changed.
! `dim1` to `dim6` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__d1]], [[obj_Read_d6]]

INTERFACE
  MODULE SUBROUTINE obj_Read__d6(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5, dim6)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals(:, :, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
    INTEGER(I4B), INTENT(OUT) :: dim6
    !! extent of data written in vals along dimension 6
  END SUBROUTINE obj_Read__d6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-7 array of Real64
!
! Reads a rank-7 array of `REAL64` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 7.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Read_d1]], [[obj_Write_d7]], [[obj_Read__d7]]

INTERFACE
  MODULE SUBROUTINE obj_Read_d7(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :, :, :)
    !! a rank-7 array of Real64 read from the dataset
  END SUBROUTINE obj_Read_d7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-7 array of Real64 without allocating vals
!
! Reads a rank-7 array of `REAL64` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim7)`. The rest of `vals` is not
! changed.
! `dim1` to `dim7` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__d1]], [[obj_Read_d7]]

INTERFACE
  MODULE SUBROUTINE obj_Read__d7(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5, dim6, dim7)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL64), INTENT(INOUT) :: vals(:, :, :, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
    INTEGER(I4B), INTENT(OUT) :: dim6
    !! extent of data written in vals along dimension 6
    INTEGER(I4B), INTENT(OUT) :: dim7
    !! extent of data written in vals along dimension 7
  END SUBROUTINE obj_Read__d7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a scalar of Real32
!
! Reads a scalar of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened.
! The dataset must have one entry, otherwise an error is raised.
! @endnote
!
! Changes:
!   - 2026-12-15: Checks the number of entries in DEBUG mode
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Write_test_2.F90)
!
! See also: [[obj_Read_s1]], [[obj_Write_s0]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s0(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals
    !! a scalar of Real32 read from the dataset
  END SUBROUTINE obj_Read_s0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-1 array of Real32
!
! Reads a rank-1 array of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the size of the dataset.
! If `vals` is allocated with another size, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 1.
! @endnote
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Write_test_2.F90)
!
! See also: [[obj_Write_s1]], [[obj_Read__s1]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s1(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! a rank-1 array of Real32 read from the dataset
  END SUBROUTINE obj_Read_s1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-1 array of Real32 without allocating vals
!
! Reads a rank-1 array of `REAL32` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:tsize)`. The rest of `vals` is not changed.
! `tsize` returns the size of the dataset.
! It is zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Read__test_2.F90)
!
! See also: [[obj_Read_s1]]

INTERFACE
  MODULE SUBROUTINE obj_Read__s1(obj, dsetname, vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals(:)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! size of data written in vals
  END SUBROUTINE obj_Read__s1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-2 array of Real32
!
! Reads a rank-2 array of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 2.
! @endnote
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Write_test_2.F90)
!
! See also: [[obj_Read_s1]], [[obj_Write_s2]], [[obj_Read__s2]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s2(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! a rank-2 array of Real32 read from the dataset
  END SUBROUTINE obj_Read_s2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of Real32 without allocating vals
!
! Reads a rank-2 array of `REAL32` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:nrow, 1:ncol)`. The rest of `vals` is not
! changed.
! `nrow` and `ncol` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_s2]]

INTERFACE
  MODULE SUBROUTINE obj_Read__s2(obj, dsetname, vals, nrow, ncol)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals(:, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in vals
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in vals
  END SUBROUTINE obj_Read__s2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-3 array of Real32
!
! Reads a rank-3 array of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 3.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Read_s1]], [[obj_Write_s3]], [[obj_Read__s3]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s3(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :)
    !! a rank-3 array of Real32 read from the dataset
  END SUBROUTINE obj_Read_s3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of Real32 without allocating vals
!
! Reads a rank-3 array of `REAL32` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, 1:dim2, 1:dim3)`. The rest of `vals` is
! not changed.
! `dim1`, `dim2` and `dim3` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_s3]]

INTERFACE
  MODULE SUBROUTINE obj_Read__s3(obj, dsetname, vals, dim1, dim2, dim3)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals(:, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
  END SUBROUTINE obj_Read__s3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-4 array of Real32
!
! Reads a rank-4 array of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 4.
! @endnote
!
! See also: [[obj_Read_s1]], [[obj_Write_s4]], [[obj_Read__s4]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s4(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :)
    !! a rank-4 array of Real32 read from the dataset
  END SUBROUTINE obj_Read_s4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-4 array of Real32 without allocating vals
!
! Reads a rank-4 array of `REAL32` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim4)`. The rest of `vals` is
! not changed.
! `dim1` to `dim4` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_s4]]

INTERFACE
  MODULE SUBROUTINE obj_Read__s4(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals(:, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
  END SUBROUTINE obj_Read__s4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-5 array of Real32
!
! Reads a rank-5 array of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 5.
! @endnote
!
! See also: [[obj_Read_s1]], [[obj_Write_s5]], [[obj_Read__s5]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s5(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :)
    !! a rank-5 array of Real32 read from the dataset
  END SUBROUTINE obj_Read_s5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-5 array of Real32 without allocating vals
!
! Reads a rank-5 array of `REAL32` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim5)`. The rest of `vals` is
! not changed.
! `dim1` to `dim5` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_s5]]

INTERFACE
  MODULE SUBROUTINE obj_Read__s5(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals(:, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
  END SUBROUTINE obj_Read__s5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-6 array of Real32
!
! Reads a rank-6 array of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 6.
! @endnote
!
! See also: [[obj_Read_s1]], [[obj_Write_s6]], [[obj_Read__s6]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s6(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :, :)
    !! a rank-6 array of Real32 read from the dataset
  END SUBROUTINE obj_Read_s6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-6 array of Real32 without allocating vals
!
! Reads a rank-6 array of `REAL32` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim6)`. The rest of `vals` is
! not changed.
! `dim1` to `dim6` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_s6]]

INTERFACE
  MODULE SUBROUTINE obj_Read__s6(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5, dim6)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals(:, :, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
    INTEGER(I4B), INTENT(OUT) :: dim6
    !! extent of data written in vals along dimension 6
  END SUBROUTINE obj_Read__s6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-7 array of Real32
!
! Reads a rank-7 array of `REAL32` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 7.
! @endnote
!
! See also: [[obj_Read_s1]], [[obj_Write_s7]], [[obj_Read__s7]]

INTERFACE
  MODULE SUBROUTINE obj_Read_s7(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :, :, :)
    !! a rank-7 array of Real32 read from the dataset
  END SUBROUTINE obj_Read_s7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-7 array of Real32 without allocating vals
!
! Reads a rank-7 array of `REAL32` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
! The call is `obj%Read_`.
!
! The data goes to `vals(1:dim1, ..., 1:dim7)`. The rest of `vals` is
! not changed.
! `dim1` to `dim7` return the extents of the dataset.
! They are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_s7]]

INTERFACE
  MODULE SUBROUTINE obj_Read__s7(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5, dim6, dim7)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    REAL(REAL32), INTENT(INOUT) :: vals(:, :, :, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
    INTEGER(I4B), INTENT(OUT) :: dim6
    !! extent of data written in vals along dimension 6
    INTEGER(I4B), INTENT(OUT) :: dim7
    !! extent of data written in vals along dimension 7
  END SUBROUTINE obj_Read__s7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a scalar of Int32
!
! Reads a scalar of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened.
! The dataset must have one entry, otherwise an error is raised.
! @endnote
!
! Changes:
!   - 2026-12-15: Checks the number of entries in DEBUG mode
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Write_test_3.F90)
! - [test 3](|classes|HDF5File/examples/Read_test_3.F90)
!   reads datasets with one entry and with several entries
!
! See also: [[obj_Read_n1]], [[obj_Write_n0]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n0(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals
    !! a scalar of Int32 read from the dataset
  END SUBROUTINE obj_Read_n0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-1 array of Int32
!
! Reads a rank-1 array of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 1.
! @endnote
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Write_test_3.F90)
!
! See also: [[obj_Write_n1]], [[obj_Read__n1]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n1(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! a rank-1 array of Int32 read from the dataset
  END SUBROUTINE obj_Read_n1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-1 array of Int32 into a preallocated array
!
! Reads a rank-1 array of `INTEGER(I4B)` from the dataset `dsetname`
! into `vals`. The call is `obj%Read_`.
!
! This routine never allocates `vals`.
! It stores the data in `vals(1:tsize)` and leaves the rest of `vals`
! unchanged.
! It returns the number of entries read in `tsize`.
! `tsize` is zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset.
! In DEBUG mode an error is raised if it is smaller.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_n1]]

INTERFACE
  MODULE SUBROUTINE obj_Read__n1(obj, dsetname, vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals(:)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! size of data written in vals
  END SUBROUTINE obj_Read__n1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-2 array of Int32
!
! Reads a rank-2 array of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 2.
! @endnote
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Write_test_3.F90)
!
! See also: [[obj_Read_n1]], [[obj_Write_n2]], [[obj_Read__n2]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n2(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! a rank-2 array of Int32 read from the dataset
  END SUBROUTINE obj_Read_n2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of Int32 into a preallocated array
!
! Reads a rank-2 array of `INTEGER(I4B)` from the dataset `dsetname`
! into `vals`. The call is `obj%Read_`.
!
! This routine never allocates `vals`.
! It stores the data in `vals(1:nrow, 1:ncol)` and leaves the rest of
! `vals` unchanged.
! It returns the number of rows and columns read in `nrow` and `ncol`.
! Both are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised if it is smaller.
! Release builds do not check this.
! @endnote
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Read__test_2.F90)
!
! See also: [[obj_Read__s1]], [[obj_Read_n2]]

INTERFACE
  MODULE SUBROUTINE obj_Read__n2(obj, dsetname, vals, nrow, ncol)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals(:, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in vals
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in vals
  END SUBROUTINE obj_Read__n2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-3 array of Int32
!
! Reads a rank-3 array of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 3.
! @endnote
!
! See also: [[obj_Read_n1]], [[obj_Write_n3]], [[obj_Read__n3]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n3(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :)
    !! a rank-3 array of Int32 read from the dataset
  END SUBROUTINE obj_Read_n3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of Int32 into a preallocated array
!
! Reads a rank-3 array of `INTEGER(I4B)` from the dataset `dsetname`
! into `vals`. The call is `obj%Read_`.
!
! This routine never allocates `vals`.
! It stores the data in `vals(1:dim1, 1:dim2, 1:dim3)` and leaves the
! rest of `vals` unchanged.
! It returns the extents of the data in `dim1`, `dim2` and `dim3`.
! All three are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised if it is smaller.
! Release builds do not check this.
! @endnote
!
! Examples
!
! - [test 7](|classes|HDF5File/examples/Write_test_7.F90)
!
! See also: [[obj_Read__s1]], [[obj_Read_n3]]

INTERFACE
  MODULE SUBROUTINE obj_Read__n3(obj, dsetname, vals, dim1, dim2, dim3)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals(:, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
  END SUBROUTINE obj_Read__n3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-4 array of Int32
!
! Reads a rank-4 array of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 4.
! @endnote
!
! See also: [[obj_Read_n1]], [[obj_Write_n4]], [[obj_Read__n4]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n4(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :)
    !! a rank-4 array of Int32 read from the dataset
  END SUBROUTINE obj_Read_n4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-4 array of Int32 into a preallocated array
!
! Reads a rank-4 array of `INTEGER(I4B)` from the dataset `dsetname`
! into `vals`. The call is `obj%Read_`.
!
! This routine never allocates `vals`.
! It stores the data in `vals(1:dim1, ..., 1:dim4)` and leaves the rest
! of `vals` unchanged.
! It returns the extents of the data in `dim1` to `dim4`.
! All four are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised if it is smaller.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_n4]]

INTERFACE
  MODULE SUBROUTINE obj_Read__n4(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals(:, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
  END SUBROUTINE obj_Read__n4
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-5 array of Int32
!
! Reads a rank-5 array of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 5.
! @endnote
!
! See also: [[obj_Read_n1]], [[obj_Write_n5]], [[obj_Read__n5]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n5(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :)
    !! a rank-5 array of Int32 read from the dataset
  END SUBROUTINE obj_Read_n5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-5 array of Int32 into a preallocated array
!
! Reads a rank-5 array of `INTEGER(I4B)` from the dataset `dsetname`
! into `vals`. The call is `obj%Read_`.
!
! This routine never allocates `vals`.
! It stores the data in `vals(1:dim1, ..., 1:dim5)` and leaves the rest
! of `vals` unchanged.
! It returns the extents of the data in `dim1` to `dim5`.
! All five are zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset along each dimension.
! In DEBUG mode an error is raised if it is smaller.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read__s1]], [[obj_Read_n5]]

INTERFACE
  MODULE SUBROUTINE obj_Read__n5(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals(:, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
  END SUBROUTINE obj_Read__n5
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-6 array of Int32
!
! Reads a rank-6 array of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 6.
! @endnote
!
! See also: [[obj_Read_n1]], [[obj_Write_n6]], [[obj_Read__n6]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n6(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :, :)
    !! a rank-6 array of Int32 read from the dataset
  END SUBROUTINE obj_Read_n6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-6 array of integer without allocating vals
!
! Reads a rank-6 integer dataset into `vals` without allocating `vals`.
! The call is `obj%Read_`.
!
! The routine returns the extents of the dataset in `dim1` to `dim6`.
! It stores the data in `vals(1:dim1, ..., 1:dim6)`.
! The rest of `vals` is not changed.
!
! The extents are set to zero at the start.
!
! @note
! `vals` must be at least as large as the dataset along every dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read_n6]]

INTERFACE
  MODULE SUBROUTINE obj_Read__n6(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5, dim6)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals(:, :, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
    INTEGER(I4B), INTENT(OUT) :: dim6
    !! extent of data written in vals along dimension 6
  END SUBROUTINE obj_Read__n6
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-07
! summary: Read a rank-7 array of Int32
!
! Reads a rank-7 array of `INTEGER(I4B)` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another shape, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 7.
! @endnote
!
! See also: [[obj_Read_n1]], [[obj_Write_n7]], [[obj_Read__n7]]

INTERFACE
  MODULE SUBROUTINE obj_Read_n7(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :, :, :, :, :)
    !! a rank-7 array of Int32 read from the dataset
  END SUBROUTINE obj_Read_n7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-7 array of integer without allocating vals
!
! Reads a rank-7 integer dataset into `vals` without allocating `vals`.
! The call is `obj%Read_`.
!
! The routine returns the extents of the dataset in `dim1` to `dim7`.
! It stores the data in `vals(1:dim1, ..., 1:dim7)`.
! The rest of `vals` is not changed.
!
! The extents are set to zero at the start.
!
! @note
! `vals` must be at least as large as the dataset along every dimension.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! See also: [[obj_Read_n7]]

INTERFACE
  MODULE SUBROUTINE obj_Read__n7(obj, dsetname, vals, dim1, dim2, dim3, &
                                 dim4, dim5, dim6, dim7)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(INOUT) :: vals(:, :, :, :, :, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent of data written in vals along dimension 4
    INTEGER(I4B), INTENT(OUT) :: dim5
    !! extent of data written in vals along dimension 5
    INTEGER(I4B), INTENT(OUT) :: dim6
    !! extent of data written in vals along dimension 6
    INTEGER(I4B), INTENT(OUT) :: dim7
    !! extent of data written in vals along dimension 7
  END SUBROUTINE obj_Read__n7
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-08
! summary: Read a scalar of String
!
! Reads a scalar `String` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! HDF5 can store a string in two ways.
! The routine finds out which one the dataset uses.
!
! 1. A fixed-length string, written by `Write` with `String` data.
!    The routine reads it with [[obj_Read_st0]].
! 2. An array of single characters, written by `Write` with a character
!    variable.
!    The routine reads it with [[obj_Read_ca0]].
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
! - [test 6](|classes|HDF5File/examples/Write_test_6.F90)
! - [test 8](|classes|HDF5File/examples/Write_test_8.F90)
!
! See also: [[obj_Write_st0]], [[obj_Read_st1_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st0_helper(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(INOUT) :: vals
    !! a scalar of String read from the dataset
  END SUBROUTINE obj_Read_st0_helper
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-08
! summary: Read a scalar of String of fixed length
!
! Reads a scalar `String` stored as a fixed-length string.
! The stored string has length `length_max`.
! The routine removes C null characters from the result.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened.
! The dataset must have one entry, otherwise an error is raised.
! @endnote
!
! Changes:
!   - 2026-12-15: Checks the number of entries in DEBUG mode
!
! See also: [[obj_Read_st0_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st0(obj, dsetname, length_max, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(IN) :: length_max
    !! length of the stored strings
    TYPE(String), INTENT(INOUT) :: vals
    !! a scalar of String read from the dataset
  END SUBROUTINE obj_Read_st0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-08
! summary: Read a scalar of String stored as single characters
!
! Reads a dataset of single characters into one scalar `String`.
! The dataset must have rank 1.
!
! This routine is not bound to the `Read` generic.
! Use [[obj_Read_st0_helper]] instead.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 1.
! @endnote
!
! See also: [[obj_Read_st0_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_ca0(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(INOUT) :: vals
    !! a scalar of String read from the dataset
  END SUBROUTINE obj_Read_ca0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-08
! summary: Read a rank-1 array of String
!
! Reads a rank-1 array of `String` from the dataset `dsetname`.
! The call is `obj%Read`.
!
! HDF5 can store strings in two ways.
! The routine finds out which one the dataset uses.
!
! 1. Fixed-length strings, written by `Write` with `String` data.
!    The routine reads them with [[obj_Read_st1]].
! 2. An array of single characters, written by `Write` with a character
!    variable.
!    The routine reads it with [[obj_Read_ca1]].
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another size, it is deallocated and
! allocated again.
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
! - [test 8](|classes|HDF5File/examples/Write_test_8.F90)
! - [test 10](|classes|HDF5File/examples/Write_test_10.F90)
!
! See also: [[obj_Write_st1_helper]], [[obj_Read__st1]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st1_helper(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! a rank-1 array of String read from the dataset
  END SUBROUTINE obj_Read_st1_helper
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-1 array of String of fixed length
!
! Reads a rank-1 array of `String` stored as fixed-length strings.
! Each stored string has length `length_max`.
! The routine removes C null characters from the result.
!
! `vals` gets the shape of the dataset.
! If `vals` is allocated with another size, it is deallocated and
! allocated again.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 1.
! @endnote
!
! See also: [[obj_Read_st1_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st1(obj, dsetname, length_max, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(IN) :: length_max
    !! length of the stored strings
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! a rank-1 array of String read from the dataset
  END SUBROUTINE obj_Read_st1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-1 array of String stored as single characters
!
! Reads a rank-2 dataset of single characters into a rank-1 array of
! `String`.
! The first dimension holds the characters of one string.
! The second dimension is the number of strings.
!
! `vals` gets the size of the second dimension.
! If `vals` is allocated with another size, it is deallocated and
! allocated again.
!
! This routine is not bound to the `Read` generic.
! Use [[obj_Read_st1_helper]] instead.
!
! @note
! In DEBUG mode an error is raised if the file is not open with read
! access.
! An error is also raised if the dataset cannot be opened or is not
! rank 2.
! @endnote
!
! See also: [[obj_Read_st1_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_ca1(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! a rank-1 array of String read from the dataset
  END SUBROUTINE obj_Read_ca1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-1 array of String without allocating vals
!
! Reads a rank-1 `String` dataset into `vals` without allocating `vals`.
! The call is `obj%Read_`.
!
! The routine returns the size of the dataset in `tsize`.
! It stores the data in `vals(1:tsize)`.
! The rest of `vals` is not changed.
!
! `tsize` is set to zero at the start.
! It stays zero if the dataset cannot be read.
!
! @note
! `vals` must be at least as large as the dataset.
! In DEBUG mode an error is raised otherwise.
! Release builds do not check this.
! @endnote
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Read__test_4.F90)
!
! See also: [[obj_Read_st1_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read__st1(obj, dsetname, vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(INOUT) :: vals(:)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! size of data written in vals
  END SUBROUTINE obj_Read__st1
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of String
!
! Reads a rank-2 array of `String` from the dataset `dsetname`.
! It works for both ways in which strings are stored.
!
! 1. Fixed-length strings, written by `Write` with `String` data.
! 2. Single characters, written by `Write` with a character variable.
!
! The routine checks which way the dataset uses and reads it.
! It allocates `vals` to the shape of the dataset.
! If `vals` is already allocated with another shape, it reallocates it.
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Read_test_2.F90)
!   with a reallocated `vals`
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
!
! See also: [[obj_Write_st2_helper]], [[obj_Read__st2]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st2_helper(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! a rank-2 array of String read from the dataset
  END SUBROUTINE obj_Read_st2_helper
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of String of fixed length
!
! Reads a rank-2 array of `String` stored as fixed-length strings.
! The stored strings have the length `length_max`.
! The routine removes C null characters from the strings.
!
! It allocates `vals` to the shape of the dataset.
! If `vals` is already allocated with another shape, it reallocates it.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 2.
!
! Examples
!
! - [test 2](|classes|HDF5File/examples/Read_test_2.F90)
!
! See also: [[obj_Read_st2_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st2(obj, dsetname, length_max, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(IN) :: length_max
    !! length of the stored strings
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! a rank-2 array of String read from the dataset
  END SUBROUTINE obj_Read_st2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of String stored as single characters
!
! Reads a rank-3 array of single characters into a rank-2 array of
! `String`. The first dimension of the dataset holds the characters of
! each string.
!
! It allocates `vals` to the shape of the dataset without its first
! dimension. If `vals` is already allocated with another shape, it
! reallocates it.
!
! This routine is not bound to `READ`. Use [[obj_Read_st2_helper]], which
! calls it when needed.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 3.
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/Write_test_5.F90)
!
! See also: [[obj_Read_st2_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_ca2(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! a rank-2 array of String read from the dataset
  END SUBROUTINE obj_Read_ca2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of String without allocating vals
!
! Reads a rank-2 array of `String` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
!
! The routine stores the data in `vals(1:nrow, 1:ncol)`. It does not
! change the rest of `vals`. It returns the extent of the data in `nrow`
! and `ncol`.
!
! @note
! `vals` must be at least as large as the dataset in each dimension. In
! debug mode, the routine raises an error if it is not. In release
! mode, it does not check this.
! @endnote
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Read__test_4.F90)
!
! See also: [[obj_Read__st1]], [[obj_Read_st2_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read__st2(obj, dsetname, vals, nrow, ncol)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(INOUT) :: vals(:, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in vals
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in vals
  END SUBROUTINE obj_Read__st2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of String
!
! Reads a rank-3 array of `String` from the dataset `dsetname`.
! It works for both ways in which strings are stored.
!
! 1. Fixed-length strings, written by `Write` with `String` data.
! 2. Single characters, written by `Write` with a character variable.
!
! The routine checks which way the dataset uses and reads it.
! It allocates `vals` to the shape of the dataset.
! If `vals` is already allocated with another shape, it reallocates it.
!
! Examples
!
! - [test 9](|classes|HDF5File/examples/Write_test_9.F90)
!
! See also: [[obj_Read_st2_helper]], [[obj_Write_st3_helper]],
!   [[obj_Read__st3]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st3_helper(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :)
    !! a rank-3 array of String read from the dataset
  END SUBROUTINE obj_Read_st3_helper
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of String of fixed length
!
! Reads a rank-3 array of `String` stored as fixed-length strings.
! The stored strings have the length `length_max`.
! The routine removes C null characters from the strings.
!
! It allocates `vals` to the shape of the dataset.
! If `vals` is already allocated with another shape, it reallocates it.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 3.
!
! Examples
!
! - [test 9](|classes|HDF5File/examples/Write_test_9.F90)
!
! See also: [[obj_Read_st3_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_st3(obj, dsetname, length_max, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    INTEGER(I4B), INTENT(IN) :: length_max
    !! length of the stored strings
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :)
    !! a rank-3 array of String read from the dataset
  END SUBROUTINE obj_Read_st3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of String stored as single characters
!
! Reads a rank-4 array of single characters into a rank-3 array of
! `String`. The first dimension of the dataset holds the characters of
! each string.
!
! It allocates `vals` to the shape of the dataset without its first
! dimension. If `vals` is already allocated with another shape, it
! reallocates it.
!
! This routine is not bound to `READ`. Use [[obj_Read_st3_helper]], which
! calls it when needed.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 4.
!
! See also: [[obj_Read_st3_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_ca3(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :)
    !! a rank-3 array of String read from the dataset
  END SUBROUTINE obj_Read_ca3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of String without allocating vals
!
! Reads a rank-3 array of `String` from the dataset `dsetname` into
! `vals`. It does not allocate `vals`.
!
! The routine stores the data in `vals(1:dim1, 1:dim2, 1:dim3)`. It does
! not change the rest of `vals`. It returns the extent of the data in
! `dim1`, `dim2` and `dim3`.
!
! @note
! `vals` must be at least as large as the dataset in each dimension. In
! debug mode, the routine raises an error if it is not. In release
! mode, it does not check this.
! @endnote
!
! Examples
!
! - [test 9](|classes|HDF5File/examples/Write_test_9.F90)
!
! See also: [[obj_Read__st1]], [[obj_Read_st3_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read__st3(obj, dsetname, vals, dim1, dim2, dim3)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    TYPE(String), INTENT(INOUT) :: vals(:, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
  END SUBROUTINE obj_Read__st3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a character variable
!
! Reads a dataset of single characters into the character variable
! `vals`. The dataset is the one that `Write` creates from a character
! variable.
!
! The routine fills `vals` with blanks first. Then it copies the
! characters of the dataset into `vals`.
!
! @note
! `LEN(vals)` must not be smaller than the size of the dataset.
! @endnote
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 1.
! - The dataset has more characters than `LEN(vals)`. The routine then
!   leaves `vals` unchanged.
!
! Changes:
!   - 2026-12-15: Checks the length of `vals` in debug mode
!
! Examples
!
! - [test 6](|classes|HDF5File/examples/Write_test_6.F90)
! - [test 4](|classes|HDF5File/examples/Read_test_4.F90)
!   reads into variables of equal, longer and shorter length
!
! See also: [[obj_Write_c1]], [[obj_Read_st0_helper]]

INTERFACE
  MODULE SUBROUTINE obj_Read_c1(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    CHARACTER(LEN=*), INTENT(INOUT) :: vals
    !! character variable read from the dataset
  END SUBROUTINE obj_Read_c1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a scalar of logical
!
! Reads a logical scalar from the dataset `dsetname`.
!
! The dataset can hold any of these forms.
!
! - The enum `{FALSE, TRUE}` that `Write` creates.
! - The characters `T` and `F`, as in older files.
! - Integers, where 0 is false.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The dataset does not have exactly one entry.
!
! Changes:
!   - 2026-12-15: Checks the number of entries in DEBUG mode
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Write_test_4.F90)
!
! See also: [[obj_Read_b1]], [[obj_Write_b0]]

INTERFACE
  MODULE SUBROUTINE obj_Read_b0(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(INOUT) :: vals
    !! a scalar of logical read from the dataset
  END SUBROUTINE obj_Read_b0
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a rank-1 array of logical
!
! Reads a rank-1 logical array from the dataset `dsetname`.
!
! `vals` is allocated to the shape of the dataset. If it is already
! allocated with another shape, it is deallocated and allocated again.
!
! The dataset can hold any of these forms.
!
! - The enum `{FALSE, TRUE}` that `Write` creates.
! - The characters `T` and `F`, as in older files.
! - Integers, where 0 is false.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 1.
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Write_test_4.F90)
! - [test 10](|classes|HDF5File/examples/Write_test_10.F90)
! - [test 1](|classes|HDF5File/examples/LogicalFormat_test_1.F90)
!   with the storage format and the old `T`/`F` form
!
! See also: [[obj_Write_b1]], [[obj_Read__b1]]

INTERFACE
  MODULE SUBROUTINE obj_Read_b1(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! a rank-1 array of logical read from the dataset
  END SUBROUTINE obj_Read_b1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-1 array of logical without allocating vals
!
! Reads a rank-1 logical array from the dataset `dsetname` into `vals`.
! The routine does not allocate `vals`.
!
! It returns the extent of the data in `tsize`.
! It writes the data to `vals(1:tsize)` and leaves the rest of `vals`
! unchanged.
!
! `vals` must be at least as large as the dataset. The routine sets
! `tsize` to zero before it reads.
!
! The dataset can hold any of these forms.
!
! - The enum `{FALSE, TRUE}` that `Write` creates.
! - The characters `T` and `F`, as in older files.
! - Integers, where 0 is false.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 1.
! - `SIZE(vals)` is smaller than the dataset extent.
!
! In release builds, the routine does not check the sizes.
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Read__test_3.F90)
!
! See also: [[obj_Read_b1]]

INTERFACE
  MODULE SUBROUTINE obj_Read__b1(obj, dsetname, vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(INOUT) :: vals(:)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! size of data written in vals
  END SUBROUTINE obj_Read__b1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a rank-2 array of logical
!
! Reads a rank-2 logical array from the dataset `dsetname`.
!
! `vals` is allocated to the shape of the dataset. If it is already
! allocated with another shape, it is deallocated and allocated again.
!
! The dataset can hold any of these forms.
!
! - The enum `{FALSE, TRUE}` that `Write` creates.
! - The characters `T` and `F`, as in older files.
! - Integers, where 0 is false.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 2.
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/Write_test_4.F90)
!
! See also: [[obj_Read_b1]], [[obj_Write_b2]], [[obj_Read__b2]]

INTERFACE
  MODULE SUBROUTINE obj_Read_b2(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! a rank-2 array of logical read from the dataset
  END SUBROUTINE obj_Read_b2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-2 array of logical without allocating vals
!
! Reads a rank-2 logical array from the dataset `dsetname` into `vals`.
! The routine does not allocate `vals`.
!
! It returns the extents of the data in `nrow` and `ncol`.
! It writes the data to `vals(1:nrow, 1:ncol)` and leaves the rest of
! `vals` unchanged.
!
! `vals` must be at least as large as the dataset along both dimensions.
! The routine sets `nrow` and `ncol` to zero before it reads.
!
! The dataset can hold any of these forms.
!
! - The enum `{FALSE, TRUE}` that `Write` creates.
! - The characters `T` and `F`, as in older files.
! - Integers, where 0 is false.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 2.
! - `SIZE(vals, i)` is smaller than the dataset extent along dimension
!   `i`.
!
! In release builds, the routine does not check the sizes.
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Read__test_3.F90)
!
! See also: [[obj_Read__b1]], [[obj_Read_b2]]

INTERFACE
  MODULE SUBROUTINE obj_Read__b2(obj, dsetname, vals, nrow, ncol)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(INOUT) :: vals(:, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in vals
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in vals
  END SUBROUTINE obj_Read__b2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a rank-3 array of logical
!
! Reads a rank-3 logical array from the dataset `dsetname`.
!
! `vals` is allocated to the shape of the dataset. If it is already
! allocated with another shape, it is deallocated and allocated again.
!
! The dataset can hold any of these forms.
!
! - The enum `{FALSE, TRUE}` that `Write` creates.
! - The characters `T` and `F`, as in older files.
! - Integers, where 0 is false.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 3.
!
! Changes:
!   - 2026-10-26: implemented (it was a stub)
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/LogicalFormat_test_1.F90)
!   with the storage format and the old `T`/`F` form
!
! See also: [[obj_Read_b1]], [[obj_Write_b3]], [[obj_Read__b3]]

INTERFACE
  MODULE SUBROUTINE obj_Read_b3(obj, dsetname, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: vals(:, :, :)
    !! a rank-3 array of logical read from the dataset
  END SUBROUTINE obj_Read_b3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Read_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Read a rank-3 array of logical without allocating vals
!
! Reads a rank-3 logical array from the dataset `dsetname` into `vals`.
! The routine does not allocate `vals`.
!
! It returns the extents of the data in `dim1`, `dim2` and `dim3`.
! It writes the data to `vals(1:dim1, 1:dim2, 1:dim3)` and leaves the
! rest of `vals` unchanged.
!
! `vals` must be at least as large as the dataset along every dimension.
! The routine sets `dim1`, `dim2` and `dim3` to zero before it reads.
!
! The dataset can hold any of these forms.
!
! - The enum `{FALSE, TRUE}` that `Write` creates.
! - The characters `T` and `F`, as in older files.
! - Integers, where 0 is false.
!
! In debug mode, the routine raises an error in these cases.
!
! - The file is not open with read access.
! - The dataset cannot be opened.
! - The rank of the dataset is not 3.
! - `SIZE(vals, i)` is smaller than the dataset extent along dimension
!   `i`.
!
! In release builds, the routine does not check the sizes.
!
! Examples
!
! - [test 3](|classes|HDF5File/examples/Read__test_3.F90)
!
! See also: [[obj_Read__b1]], [[obj_Read_b3]]

INTERFACE
  MODULE SUBROUTINE obj_Read__b3(obj, dsetname, vals, dim1, dim2, dim3)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! dataset name with full path
    LOGICAL(LGT), INTENT(INOUT) :: vals(:, :, :)
    !! vals will be filled with entries read from the dataset
    !! SIZE(vals, i) >= extent i
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent of data written in vals along dimension 1
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent of data written in vals along dimension 2
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent of data written in vals along dimension 3
  END SUBROUTINE obj_Read__b3
END INTERFACE

!----------------------------------------------------------------------------
!                                                            WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Write a String attribute
!
! Writes a `String` attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist. `attr_val` can be empty.
!
! If the attribute exists and overwriting is allowed, the routine
! deletes it and creates it again. The new value can have another length
! or type. Overwriting is allowed in the modes `NEW` and `OVERWRITE`, and
! after `SetOverwriteStat(.TRUE.)`.
!
! If overwriting is not allowed, as in mode `WRITE`, the attribute stays
! unchanged. In debug mode, the routine raises an error.
!
! The same rules hold for the character, integer and real attributes.
!
! The routine stores the value as a fixed-length string with the padding
! `H5T_STR_NULLPAD`, like the string datasets.
!
! Changes:
!   - 2026-12-15: the padding is `H5T_STR_NULLPAD`, not blanks
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/WriteAttribute_test_1.F90)
! - [test 2](|classes|HDF5File/examples/WriteAttribute_test_2.F90)
!   writes a longer value over a shorter one
! - [test 3](|classes|HDF5File/examples/WriteAttribute_test_3.F90)
!   with a shorter value, another type and an empty `String`
! - [test 6](|classes|HDF5File/examples/WriteAttribute_test_6.F90)
!   checks the padding in the file
!
! See also: [[obj_ReadAttribute_st0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_st0(obj, obj_name, attr_name, &
                                           attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    TYPE(String), INTENT(IN) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_WriteAttribute_st0
END INTERFACE

!----------------------------------------------------------------------------
!                                                            WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Write a character attribute
!
! Writes a character attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The routine removes trailing blanks from `attr_val`.
! It stores the value as a string attribute.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/WriteAttribute_test_1.F90)
! - [test 2](|classes|HDF5File/examples/WriteAttribute_test_2.F90)
! - [test 3](|classes|HDF5File/examples/WriteAttribute_test_3.F90)
!
! See also: [[obj_WriteAttribute_st0]], [[obj_ReadAttribute_c0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_c0(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    CHARACTER(LEN=*), INTENT(IN) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_WriteAttribute_c0
END INTERFACE

!----------------------------------------------------------------------------
!                                                            WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Write an integer attribute
!
! Writes an integer attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The HDF5 type follows the kind of `attr_val`.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/WriteAttribute_test_1.F90)
! - [test 3](|classes|HDF5File/examples/WriteAttribute_test_3.F90)
!   replaces an integer attribute by a real one
!
! See also: [[obj_WriteAttribute_st0]], [[obj_ReadAttribute_i0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_i0(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(I4B), INTENT(IN) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_WriteAttribute_i0
END INTERFACE

!----------------------------------------------------------------------------
!                                                            WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Write a real attribute
!
! Writes a real attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The HDF5 type follows the kind of `attr_val`.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/WriteAttribute_test_1.F90)
! - [test 3](|classes|HDF5File/examples/WriteAttribute_test_3.F90)
!   replaces an integer attribute by a real one
!
! See also: [[obj_WriteAttribute_st0]], [[obj_ReadAttribute_d0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_d0(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    REAL(DFP), INTENT(IN) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_WriteAttribute_d0
END INTERFACE

!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a logical attribute
!
! Writes the scalar logical attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The routine stores the value as an enum `{FALSE=0, TRUE=1}` on an 8-bit
! integer. Logical datasets use the same storage.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/WriteAttribute_test_4.F90)
!
! See also: [[obj_WriteAttribute_i1]], [[obj_ReadAttribute_b0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_b0(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    LOGICAL(LGT), INTENT(IN) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_WriteAttribute_b0
END INTERFACE

!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a rank-1 integer attribute
!
! Writes the rank-1 integer attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The HDF5 type follows the kind of `attr_val`.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/WriteAttribute_test_4.F90)
!
! See also: [[obj_WriteAttribute_d1]], [[obj_WriteAttribute_b0]],
!   [[obj_ReadAttribute_i1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_i1(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(I4B), INTENT(IN) :: attr_val(:)
    !! values of the attribute
    !! `SIZE(attr_val)` entries
  END SUBROUTINE obj_WriteAttribute_i1
END INTERFACE

!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a rank-1 real attribute
!
! Writes the rank-1 real attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The HDF5 type follows the kind of `attr_val`.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/WriteAttribute_test_4.F90)
!
! See also: [[obj_WriteAttribute_i1]], [[obj_ReadAttribute_d1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_d1(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    REAL(DFP), INTENT(IN) :: attr_val(:)
    !! values of the attribute
    !! `SIZE(attr_val)` entries
  END SUBROUTINE obj_WriteAttribute_d1
END INTERFACE

!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a rank-1 logical attribute
!
! Writes the rank-1 logical attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The routine stores each value as an enum `{FALSE=0, TRUE=1}` on an 8-bit
! integer. Logical datasets use the same storage.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 4](|classes|HDF5File/examples/WriteAttribute_test_4.F90)
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_ReadAttribute_b1]], [[obj_WriteAttribute_b0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_b1(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    LOGICAL(LGT), INTENT(IN) :: attr_val(:)
    !! values of the attribute
  END SUBROUTINE obj_WriteAttribute_b1
END INTERFACE

!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a rank-1 String attribute
!
! Writes the rank-1 `String` attribute `attr_name` to the group or dataset
! `obj_name`. The object must exist.
!
! The routine stores the strings with a fixed length.
! The length is that of the longest string, and at least 1.
! Shorter strings are padded with NUL characters.
! `ReadAttribute` removes this padding.
! The routine does not keep trailing blanks of a value.
! Empty strings are allowed.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!   writes and reads all the vector attributes
!
! See also: [[obj_ReadAttribute_st1]], [[obj_WriteAttribute_b1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_st1(obj, obj_name, attr_name, &
                                           attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    TYPE(String), INTENT(IN) :: attr_val(:)
    !! values of the attribute
  END SUBROUTINE obj_WriteAttribute_st1
END INTERFACE

#ifdef USE_Real64
!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a Real32 attribute
!
! Writes the scalar `REAL(REAL32)` attribute `attr_name` to the group or
! dataset `obj_name`. The object must exist.
!
! This routine exists only when `DFP` is `Real64`, that is, when
! `USE_Real64` is defined.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_ReadAttribute_s0]], [[obj_WriteAttribute_d0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_s0(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    REAL(REAL32), INTENT(IN) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_WriteAttribute_s0
END INTERFACE

!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a rank-1 Real32 attribute
!
! Writes the rank-1 `REAL(REAL32)` attribute `attr_name` to the group or
! dataset `obj_name`. The object must exist.
!
! This routine exists only when `DFP` is `Real64`, that is, when
! `USE_Real64` is defined.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_ReadAttribute_s1]], [[obj_WriteAttribute_d1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_s1(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    REAL(REAL32), INTENT(IN) :: attr_val(:)
    !! values of the attribute
  END SUBROUTINE obj_WriteAttribute_s1
END INTERFACE

#endif

#ifndef USE_Int64
!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write an Int64 attribute
!
! Writes the scalar `INTEGER(INT64)` attribute `attr_name` to the group or
! dataset `obj_name`. The object must exist.
!
! This routine exists only when `I4B` is `Int32`, that is, when `USE_Int64`
! is not defined.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_ReadAttribute_l0]], [[obj_WriteAttribute_i0]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_l0(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(INT64), INTENT(IN) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_WriteAttribute_l0
END INTERFACE

!----------------------------------------------------------------------------
!                                                              WriteAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write a rank-1 Int64 attribute
!
! Writes the rank-1 `INTEGER(INT64)` attribute `attr_name` to the group or
! dataset `obj_name`. The object must exist.
!
! This routine exists only when `I4B` is `Int32`, that is, when `USE_Int64`
! is not defined.
! For the rules on an existing attribute, see [[obj_WriteAttribute_st0]].
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_ReadAttribute_l1]], [[obj_WriteAttribute_i1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteAttribute_l1(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(INT64), INTENT(IN) :: attr_val(:)
    !! values of the attribute
  END SUBROUTINE obj_WriteAttribute_l1
END INTERFACE

#endif

!----------------------------------------------------------------------------
!                                                           AttributeExists
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Returns true if an attribute exists
!
! Returns true if the group or dataset `obj_name` has the attribute
! `attr_name`.
!
! The function returns false, without an error, in these cases.
!
! 1. The file is not initiated or not open.
! 2. The object `obj_name` does not exist.
! 3. The object has no attribute `attr_name`.
!
! The root group `/` always exists.
! Use this function before `ReadAttribute` to read an optional attribute.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the attribute exists
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/AttributeExists_test_1.F90)
! - [test 1](|classes|HDF5File/examples/RootGroup_test_1.F90)
!   checks an attribute of the root group `/`
!
! See also: [[obj_ReadAttribute_st0]], [[obj_WriteAttribute_st0]]

INTERFACE
  MODULE FUNCTION obj_AttributeExists(obj, obj_name, attr_name) RESULT(ans)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name
    !! path of the group or dataset
    CHARACTER(LEN=*), INTENT(IN) :: attr_name
    !! name of the attribute
    LOGICAL(LGT) :: ans
    !! true if the attribute exists
  END FUNCTION obj_AttributeExists
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a String attribute
!
! Reads a string attribute `attr_name` of the group or dataset
! `obj_name` into the `String` variable `attr_val`.
!
! The routine removes the NUL character that HDF5 stores for an empty
! string.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! The generic binding `ReadAttribute` selects this procedure when
! `attr_val` is a `String`.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadAttribute_test_1.F90)
! - [test 1](|classes|HDF5File/examples/WriteAttribute_test_1.F90)
! - [test 2](|classes|HDF5File/examples/WriteAttribute_test_2.F90)
! - [test 3](|classes|HDF5File/examples/WriteAttribute_test_3.F90)
! - [test 1](|classes|HDF5File/examples/RootGroup_test_1.F90)
! - [test 1](|classes|HDF5File/examples/OpenHandles_test_1.F90)
!
! See also: [[obj_WriteAttribute_st0]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_st0(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    TYPE(String), INTENT(INOUT) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_ReadAttribute_st0
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a string attribute
!
! Reads a string attribute `attr_name` of the group or dataset
! `obj_name` into the `CHARACTER` variable `attr_val`.
!
! If the string is longer than `LEN(attr_val)`, the routine truncates it.
! If it is shorter, the routine pads `attr_val` with blanks.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadAttribute_test_1.F90)
!
! See also: [[obj_ReadAttribute_st0]], [[obj_WriteAttribute_c0]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_c0(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    CHARACTER(LEN=*), INTENT(INOUT) :: attr_val
    !! value of the attribute; blank padded if longer than the string
  END SUBROUTINE obj_ReadAttribute_c0
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read an integer attribute
!
! Reads an integer attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The attribute must hold exactly one value. HDF5 converts the stored type
! to the kind of `attr_val`.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadAttribute_test_1.F90)
! - [test 1](|classes|HDF5File/examples/WriteAttribute_test_1.F90)
! - [test 1](|classes|HDF5File/examples/RootGroup_test_1.F90)
!
! See also: [[obj_ReadAttribute_st0]], [[obj_WriteAttribute_i0]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_i0(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(I4B), INTENT(INOUT) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_ReadAttribute_i0
END INTERFACE

!----------------------------------------------------------------------------
!                                                             ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Read a real attribute
!
! Reads a real attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The attribute must hold exactly one value. HDF5 converts the stored type
! to `REAL(DFP)`.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadAttribute_test_1.F90)
! - [test 1](|classes|HDF5File/examples/WriteAttribute_test_1.F90)
! - [test 3](|classes|HDF5File/examples/WriteAttribute_test_3.F90)
! - [test 1](|classes|HDF5File/examples/Overwrite_test_1.F90)
! - [test 1](|classes|HDF5File/examples/Storage_test_1.F90)
!
! See also: [[obj_ReadAttribute_st0]], [[obj_WriteAttribute_d0]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_d0(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    REAL(DFP), INTENT(INOUT) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_ReadAttribute_d0
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a logical attribute
!
! Reads a logical attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The attribute must hold exactly one value. The routine converts the HDF5
! enum {FALSE, TRUE}, the characters `"T"` and `"F"` of older files, and
! integers to a logical value. Zero is false.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/LogicalFormat_test_1.F90)
! - [test 4](|classes|HDF5File/examples/WriteAttribute_test_4.F90)
!
! See also: [[obj_WriteAttribute_b0]], [[obj_ReadAttribute_b1]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_b0(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    LOGICAL(LGT), INTENT(INOUT) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_ReadAttribute_b0
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a rank-1 integer attribute
!
! Reads a rank-1 integer attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The routine allocates `attr_val` to the number of values in the attribute.
! HDF5 converts the stored type to the kind of `attr_val`.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadAttribute_test_1.F90)
! - [test 4](|classes|HDF5File/examples/WriteAttribute_test_4.F90)
!
! See also: [[obj_WriteAttribute_i1]], [[obj_ReadAttribute_d1]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_i1(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: attr_val(:)
    !! values of the attribute; allocated by the routine
  END SUBROUTINE obj_ReadAttribute_i1
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a rank-1 real attribute
!
! Reads a rank-1 real attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The routine allocates `attr_val` to the number of values in the attribute.
! HDF5 converts the stored type to `REAL(DFP)`. An integer attribute is
! converted this way.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadAttribute_test_1.F90)
! - [test 4](|classes|HDF5File/examples/WriteAttribute_test_4.F90)
!
! See also: [[obj_WriteAttribute_d1]], [[obj_ReadAttribute_i1]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_d1(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name
    !! path of the group or dataset, and
    CHARACTER(LEN=*), INTENT(IN) :: attr_name
    !! name of the attribute
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: attr_val(:)
    !! values of the attribute; allocated by the routine
  END SUBROUTINE obj_ReadAttribute_d1
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a rank-1 logical attribute
!
! Reads a rank-1 logical attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The routine allocates `attr_val` to the number of values in the attribute.
! It converts the HDF5 enum {FALSE, TRUE}, the characters `"T"` and `"F"`
! of older files, and integers to logical values. Zero is false.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/LogicalFormat_test_1.F90)
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_WriteAttribute_b1]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_b1(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: attr_val(:)
    !! values of the attribute; allocated by the routine
  END SUBROUTINE obj_ReadAttribute_b1
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a rank-1 String attribute
!
! Reads a rank-1 `String` attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The routine allocates `attr_val` to the number of values in the attribute.
! It removes the padding (blanks and NUL characters) from each value.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
! - [test 1](|classes|HDF5File/examples/StringPadding_test_1.F90)
!
! See also: [[obj_WriteAttribute_st1]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_st1(obj, obj_name, attr_name, &
                                          attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: attr_val(:)
    !! values of the attribute; allocated by the routine
  END SUBROUTINE obj_ReadAttribute_st1
END INTERFACE

#ifdef USE_Real64
!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a Real32 attribute
!
! Reads a `REAL(REAL32)` attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The attribute must hold exactly one value. HDF5 converts the stored type
! to `REAL(REAL32)`.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! This procedure exists only when `DFP` is `Real64` (`USE_Real64`).
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_WriteAttribute_s0]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_s0(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    REAL(REAL32), INTENT(INOUT) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_ReadAttribute_s0
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a rank-1 Real32 attribute
!
! Reads the rank-1 `REAL(REAL32)` attribute `attr_name` of the group or
! dataset `obj_name` into `attr_val`.
!
! The routine sizes `attr_val` to the number of values of the attribute.
! It keeps the current allocation when the size already matches.
! HDF5 converts the stored type to `REAL(REAL32)`.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! This procedure exists only when `DFP` is `Real64` (`USE_Real64`).
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadAttribute_test_1.F90)
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_WriteAttribute_s1]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_s1(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: attr_val(:)
    !! values of the attribute, allocated by the routine
  END SUBROUTINE obj_ReadAttribute_s1
END INTERFACE

#endif

#ifndef USE_Int64
!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read an Int64 attribute
!
! Reads the `INTEGER(INT64)` attribute `attr_name` of the group or dataset
! `obj_name` into `attr_val`.
!
! The attribute must hold exactly one value. HDF5 converts the stored type
! to `INTEGER(INT64)`. In DEBUG mode, the routine raises an error when the
! attribute holds more than one value. In release mode, it then leaves
! `attr_val` unchanged.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! This procedure exists only when `I4B` is `Int32`. It is absent when
! `USE_Int64` is defined.
!
! See also: [[obj_WriteAttribute_l0]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_l0(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(INT64), INTENT(INOUT) :: attr_val
    !! value of the attribute
  END SUBROUTINE obj_ReadAttribute_l0
END INTERFACE

!----------------------------------------------------------------------------
!                                                               ReadAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Read a rank-1 Int64 attribute
!
! Reads the rank-1 `INTEGER(INT64)` attribute `attr_name` of the group or
! dataset `obj_name` into `attr_val`.
!
! The routine sizes `attr_val` to the number of values of the attribute.
! It keeps the current allocation when the size already matches.
! HDF5 converts the stored type to `INTEGER(INT64)`.
!
! The object and the attribute must exist. Call `AttributeExists` first to
! test for an optional attribute.
!
! This procedure exists only when `I4B` is `Int32`. It is absent when
! `USE_Int64` is defined.
!
! Examples
!
! - [test 5](|classes|HDF5File/examples/WriteAttribute_test_5.F90)
!
! See also: [[obj_WriteAttribute_l1]]

INTERFACE
  MODULE SUBROUTINE obj_ReadAttribute_l1(obj, obj_name, attr_name, attr_val)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name, attr_name
    !! path of the group or dataset, and
    !! name of the attribute
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: attr_val(:)
    !! values of the attribute, allocated by the routine
  END SUBROUTINE obj_ReadAttribute_l1
END INTERFACE

#endif

!----------------------------------------------------------------------------
!                                                                OpenObject
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Open a group or dataset for attribute operations
!
! Opens the group or dataset `obj_name` and returns its id in `obj_id`.
! Use the id to create, open or read attributes of the object.
!
! @note
! Close the object with `close_object` when you are done. Otherwise the
! id stays open.
! @endnote
!
! In DEBUG mode, the routine raises an error when `obj_name` does not
! exist or cannot be opened.
!
! See also: [[close_object]], [[open_attribute]]

INTERFACE
  MODULE SUBROUTINE open_object(obj, obj_name, obj_id)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: obj_name
    !! path of the group or dataset
    INTEGER(HID_T), INTENT(OUT) :: obj_id
    !! id of the opened object
  END SUBROUTINE open_object
END INTERFACE

!----------------------------------------------------------------------------
!                                                                CloseObject
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-09
! summary: Close an object opened by open_object
!
! Closes the object that `open_object` opened. After the call, `obj_id` is
! no longer valid.
!
! In DEBUG mode, the routine raises an error when it cannot close the
! object.
!
! See also: [[open_object]]

INTERFACE
  MODULE SUBROUTINE close_object(obj, obj_id)
    CHARACTER(LEN=*), PARAMETER :: myName = 'close_object_HDF5FileType'
    !! name of the routine used in messages
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    INTEGER(HID_T), INTENT(IN) :: obj_id
    !! id of the object
  END SUBROUTINE close_object
END INTERFACE

!----------------------------------------------------------------------------
!                                                            CreateAttribute
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Create an attribute, replacing an existing one
!
! Creates the attribute `attr_name` on the object `obj_id` and returns its
! id in `attr_id`. The attribute has the type `atype_id` and the
! dataspace `dspace_id`.
!
! If the attribute exists and overwriting is allowed, the routine deletes
! it and creates it again. Its type and size can then change.
!
! If the attribute exists and overwriting is not allowed, the routine
! creates nothing and sets `attr_id` to -1. In DEBUG mode, it also raises
! an error.
!
! `attr_id` is also -1 when the creation fails. Write to the attribute
! and close it only when `attr_id` is greater than 0.
!
! Changes:
!   - 2026-10-26: replace an existing attribute (delete and create)
!
! See also: [[open_attribute]], [[close_attribute]]

INTERFACE
  MODULE SUBROUTINE createAttribute(obj, obj_id, attr_name, atype_id, &
                                    dspace_id, attr_id)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: attr_name
    !! name of the attribute
    INTEGER(HID_T), INTENT(IN) :: atype_id, dspace_id, obj_id
    !! data type of the attribute, dataspace of the
    !! attribute, and id of the object
    INTEGER(HID_T), INTENT(OUT) :: attr_id
    !! id of the attribute, or -1 when it is not created
  END SUBROUTINE createAttribute
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Open an existing attribute
!
! Opens the existing attribute `attr_name` of the object `obj_id` and
! returns its id in `attr_id`.
!
! @note
! Close the attribute with `close_attribute` when you are done.
! @endnote
!
! In DEBUG mode, the routine raises an error when the attribute does not
! exist or cannot be opened.
!
! See also: [[createAttribute]], [[close_attribute]]

INTERFACE
  MODULE SUBROUTINE open_attribute(obj, obj_id, attr_name, attr_id)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: attr_name
    !! name of the attribute
    INTEGER(HID_T), INTENT(IN) :: obj_id
    !! id of the object
    INTEGER(HID_T), INTENT(OUT) :: attr_id
    !! id of the attribute
  END SUBROUTINE open_attribute
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Close an attribute
!
! Closes the attribute that `open_attribute` or `createAttribute` opened.
! After the call, `attr_id` is no longer valid.
!
! In DEBUG mode, the routine raises an error when it cannot close the
! attribute.
!
! See also: [[open_attribute]]

INTERFACE
  MODULE SUBROUTINE close_attribute(obj, attr_id)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    INTEGER(HID_T), INTENT(IN) :: attr_id
    !! id of the attribute
  END SUBROUTINE close_attribute
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Append@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Append a rank-1 real array to an extendable dataset
!
! Appends `vals` to the end of the extendable dataset `dsetname`.
!
! If the dataset does not exist, the routine creates it. The dataset is
! chunked, and its size can grow without limit. The routine also creates
! missing parent groups.
!
! The chunk shape follows the chunk policy of the file. See `Initiate`
! and `HDF5ChunkPolicy_`. A chunk holds `chunkPolicy%stepsPerChunk` calls
! of `Append`. It holds at least `chunkPolicy%minBytes` and at most
! `chunkPolicy%targetBytes` of data. When compression is on, the dataset
! uses the shuffle and deflate filters of the policy.
!
! If the dataset exists, its rank must match the rank of `vals`. If it
! does not, nothing is written.
!
! @note
! The file must be open with write access. A dataset created by `Write`
! cannot be extended, so `Append` works only on datasets that `Append`
! created.
! @endnote
!
! In DEBUG mode, the routine raises an error when it fails to write.
!
! Changes:
!   - 2026-10-26: chunk shape and filters from the chunk policy
!
! Formula:
!
! Let \(n_0\) be the size of the dataset before the call. Let \(n\) be
! `SIZE(vals)`. Then
!
! $$ \text{dset}(n_0+1:n_0+n) = \text{vals}(1:n),
!    \quad \text{offset} = n_0 $$
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Append_test_1.F90)
! - [test 1](|classes|HDF5File/examples/GetExtent_test_1.F90)
!   with `GetExtent`
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
!   with `ReadSlab_`
!
! See also: [[obj_Append_d2]], [[obj_readslab_d1]], [[obj_GetExtent]]

INTERFACE
  MODULE SUBROUTINE obj_Append_d1(obj, dsetname, vals, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    REAL(DFP), TARGET, CONTIGUOUS, INTENT(IN) :: vals(:)
    !! values to append, of size `SIZE(vals)`
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: offset
    !! zero-based index of the first appended value
    !! (the size of the dataset before the call)
  END SUBROUTINE obj_Append_d1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Append@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Append a rank-2 real array to an extendable dataset
!
! Appends the columns of `vals` to the end of the extendable dataset
! `dsetname`.
!
! If the dataset does not exist, the routine creates it. The size of the
! first dimension is then fixed by this call. The second (last) dimension
! can grow without limit. The routine also creates missing parent groups.
!
! Later calls must use the same size of the first dimension. If the rank
! or the first dimension does not match, nothing is written.
!
! @note
! The file must be open with write access. The dataset must have been
! created by `Append`. A dataset created by `Write` cannot be extended.
! @endnote
!
! In DEBUG mode, the routine raises an error when it fails to write.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Append_test_1.F90)
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
!   with `ReadSlab_`
!
! See also: [[obj_Append_d1]], [[obj_AppendColumn1]]

INTERFACE
  MODULE SUBROUTINE obj_Append_d2(obj, dsetname, vals, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    REAL(DFP), TARGET, CONTIGUOUS, INTENT(IN) :: vals(:, :)
    !! values to append, of shape `SIZE(vals, 1)` by `SIZE(vals, 2)`
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: offset
    !! zero-based index of the first appended column
    !! (the size of the last dimension before the call)
  END SUBROUTINE obj_Append_d2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Append@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Append a rank-1 integer array to an extendable dataset
!
! Appends `vals` to the end of the extendable dataset `dsetname`. The
! dataset stores integers of the kind of `vals`.
!
! The routine follows the same rules as [[obj_Append_d1]]. It creates the
! dataset when it does not exist. It also creates missing parent groups.
! If the dataset exists, its rank must be 1. Otherwise nothing is written.
!
! @note
! The file must be open with write access. The dataset must have been
! created by `Append`. A dataset created by `Write` cannot be extended.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab_test_1.F90)
!   reads back with `ReadSlab`
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
!   reads back with `ReadSlab_`
!
! See also: [[obj_Append_d1]], [[obj_readslab_n1]]

INTERFACE
  MODULE SUBROUTINE obj_Append_n1(obj, dsetname, vals, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), TARGET, CONTIGUOUS, INTENT(IN) :: vals(:)
    !! values to append, of size `SIZE(vals)`
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: offset
    !! zero-based index of the first appended value
    !! the size of the dataset before the call
  END SUBROUTINE obj_Append_n1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Append@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Append a rank-2 integer array to an extendable dataset
!
! Appends the columns of `vals` to the end of the extendable dataset
! `dsetname`. The dataset stores integers of the kind of `vals`.
!
! The routine follows the same rules as [[obj_Append_d2]]. It creates the
! dataset when it does not exist. The first call fixes the size of the
! first dimension. The last dimension can grow without limit.
!
! Later calls must use the same size of the first dimension. If the rank
! or the first dimension does not match, nothing is written.
!
! @note
! The file must be open with write access. The dataset must have been
! created by `Append`. A dataset created by `Write` cannot be extended.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab_test_1.F90)
!   reads back with `ReadSlab`
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
!   reads back with `ReadSlab_`
!
! See also: [[obj_Append_d2]], [[obj_readslab_n2]]

INTERFACE
  MODULE SUBROUTINE obj_Append_n2(obj, dsetname, vals, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), TARGET, CONTIGUOUS, INTENT(IN) :: vals(:, :)
    !! values to append, of shape `SIZE(vals, 1)` by `SIZE(vals, 2)`
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: offset
    !! zero-based index of the first appended column
    !! the size of the last dimension before the call
  END SUBROUTINE obj_Append_n2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Append@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Append a rank-1 INT8 array as unsigned 8-bit integers
!
! Appends `vals` to the end of the extendable dataset `dsetname`.
!
! The dataset stores the values as unsigned 8-bit integers
! (`H5T_STD_U8LE`). This is the data type of cell types in VTK. HDF5
! converts the values from signed `INT8`. A negative value becomes 0.
! Values from 0 to 127 are stored unchanged.
!
! The routine follows the same rules as [[obj_Append_d1]]. It creates the
! dataset when it does not exist. It also creates missing parent groups.
! If the dataset exists, its rank must be 1. Otherwise nothing is written.
!
! @note
! The file must be open with write access. The dataset must have been
! created by `Append`. A dataset created by `Write` cannot be extended.
! @endnote
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab_test_1.F90)
!   reads back with `ReadSlab`
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
!   reads back with `ReadSlab_`
! - [test 1](|classes|HDF5File/examples/GetDataType_test_1.F90)
!   with `GetDataType`
!
! See also: [[obj_Append_d1]], [[obj_readslab_u1]]

INTERFACE
  MODULE SUBROUTINE obj_Append_u1(obj, dsetname, vals, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(INT8), TARGET, CONTIGUOUS, INTENT(IN) :: vals(:)
    !! values to append, of size `SIZE(vals)`
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: offset
    !! zero-based index of the first appended value
    !! the size of the dataset before the call
  END SUBROUTINE obj_Append_u1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 AppendColumn@AppendMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Append real values as one column of a dataset
!
! Adds `vals` as a new last column to the extendable dataset `dsetname`.
! The dataset has rank 2. Use this method for a time series with one
! column per time step.
!
! If the dataset does not exist, the routine creates it. This call fixes
! the number of rows, `SIZE(vals)`. The number of columns can grow without
! limit. The routine also creates missing parent groups.
!
! Later calls must use the same `SIZE(vals)`. If the rank or the number of
! rows does not match, nothing is written.
!
! The result is the same as [[obj_Append_d2]] with an array of one column.
! You can use both methods for one dataset. Note that `Append` with a
! rank-1 array makes a rank-1 dataset.
!
!```fortran
! DO istep = 1, nstep
!   CALL file%AppendColumn("/load", load)
! END DO
! ! the shape of /load is (SIZE(load), nstep)
!```
!
! @note
! The file must be open with write access. A dataset created by `Write`
! cannot be extended.
! @endnote
!
! In DEBUG mode, the routine raises an error when it fails to write.
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/AppendColumn_test_1.F90)
!
! See also: [[obj_AppendColumn2]], [[obj_Append_d2]], [[obj_GetExtent]]

INTERFACE
  MODULE SUBROUTINE obj_AppendColumn1(obj, dsetname, vals, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    REAL(DFP), CONTIGUOUS, INTENT(IN) :: vals(:)
    !! values of the new column
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: offset
    !! zero-based index of the new column
    !! (the number of columns before the call)
  END SUBROUTINE obj_AppendColumn1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 AppendColumn@AppendMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Append integer values as one column of a dataset
!
! Adds `vals` as a new last column to the extendable dataset `dsetname`.
! The dataset stores integers of the kind of `vals`.
!
! The routine follows the same rules as [[obj_AppendColumn1]].
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/AppendColumn_test_1.F90)
!
! See also: [[obj_AppendColumn1]], [[obj_Append_n2]]

INTERFACE
  MODULE SUBROUTINE obj_AppendColumn2(obj, dsetname, vals, offset)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), CONTIGUOUS, INTENT(IN) :: vals(:)
    !! values of the new column
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: offset
    !! zero-based index of the new column
    !! (the number of columns before the call)
  END SUBROUTINE obj_AppendColumn2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read a slab of a rank-1 real dataset
!
! Reads `icount` values from the dataset `dsetname`. The first value read
! is at the zero-based index `istart`.
!
! The routine allocates `vals` with size `icount`. If `vals` is already
! allocated with another size, the routine deallocates it first.
!
! The dataset can be one that `Append` created or one that `Write`
! created. It must exist, have rank 1 and contain the slab. If not,
! nothing is read, and `vals` has size 0. In DEBUG mode, the routine
! raises an error in that case.
!
! Changes:
!   - 2026-12-15: `vals` has size 0 if nothing is read
!
! Formula:
!
! Let \(s\) be `istart` and \(n\) be `icount`. Then
!
! $$ \text{vals}(1:n) = \text{dset}(s+1:s+n) $$
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Append_test_1.F90)
!
! See also: [[obj_Append_d1]], [[obj_ReadSlab_d1_]]

INTERFACE
  MODULE SUBROUTINE obj_readslab_d1(obj, dsetname, istart, icount, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first value to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of values to read
    REAL(DFP), ALLOCATABLE, TARGET, INTENT(INOUT) :: vals(:)
    !! values read, `SIZE(vals) = icount`
  END SUBROUTINE obj_readslab_d1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read a slab of a rank-2 real dataset along the last dimension
!
! Reads the columns `istart+1` to `istart+icount` of the dataset
! `dsetname`. The index `istart` is zero-based.
!
! The routine reads the first dimension whole. Its size is taken from the
! dataset. The routine allocates `vals` with the shape of the slab. If
! `vals` is already allocated with another shape, the routine deallocates
! it first.
!
! The dataset must exist, have rank 2 and contain the slab. If not,
! nothing is read, and `vals` has size 0. In DEBUG mode, the routine
! raises an error in that case.
!
! Changes:
!   - 2026-12-15: `vals` has size 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/Append_test_1.F90)
! - [test 1](|classes|HDF5File/examples/ReadSlab_test_1.F90)
!   reads a dataset that `Write` created
!
! See also: [[obj_readslab_d1]], [[obj_ReadSlab_d2_]]

INTERFACE
  MODULE SUBROUTINE obj_readslab_d2(obj, dsetname, istart, icount, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first column to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of columns to read
    REAL(DFP), ALLOCATABLE, TARGET, INTENT(INOUT) :: vals(:, :)
    !! values read, `SIZE(vals, 2) = icount`
    !! `SIZE(vals, 1)` is the size of the first dimension of the dataset
  END SUBROUTINE obj_readslab_d2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read a slab of a rank-1 integer dataset
!
! Reads `icount` values from the dataset `dsetname`. The first value read
! is at the zero-based index `istart`.
!
! The routine allocates `vals` with size `icount`. If `vals` is already
! allocated with another size, the routine deallocates it first.
!
! The dataset must exist, have rank 1 and contain the slab. If not,
! nothing is read, and `vals` has size 0. In DEBUG mode, the routine
! raises an error in that case.
!
! Changes:
!   - 2026-12-15: `vals` has size 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab_test_1.F90)
!
! See also: [[obj_readslab_d1]], [[obj_Append_n1]]

INTERFACE
  MODULE SUBROUTINE obj_readslab_n1(obj, dsetname, istart, icount, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first value to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of values to read
    INTEGER(I4B), ALLOCATABLE, TARGET, INTENT(INOUT) :: vals(:)
    !! values read, `SIZE(vals) = icount`
  END SUBROUTINE obj_readslab_n1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read a slab of a rank-2 integer dataset along the last dimension
!
! Reads the columns `istart+1` to `istart+icount` of the dataset
! `dsetname`. The index `istart` is zero-based.
!
! The routine reads the first dimension whole. Its size is taken from the
! dataset. The routine allocates `vals` with the shape of the slab. If
! `vals` is already allocated with another shape, the routine deallocates
! it first.
!
! The dataset must exist, have rank 2 and contain the slab. If not,
! nothing is read, and `vals` has size 0. In DEBUG mode, the routine
! raises an error in that case.
!
! Changes:
!   - 2026-12-15: `vals` has size 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab_test_1.F90)
!
! See also: [[obj_readslab_d2]]

INTERFACE
  MODULE SUBROUTINE obj_readslab_n2(obj, dsetname, istart, icount, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first column to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of columns to read
    INTEGER(I4B), ALLOCATABLE, TARGET, INTENT(INOUT) :: vals(:, :)
    !! values read, `SIZE(vals, 2) = icount`
    !! `SIZE(vals, 1)` is the size of the first dimension of the dataset
  END SUBROUTINE obj_readslab_n2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read a slab of a rank-1 8-bit integer dataset
!
! Reads `icount` values from the dataset `dsetname`. The first value read
! is at the zero-based index `istart`. Use it for datasets that
! [[obj_Append_u1]] wrote.
!
! The routine allocates `vals` with size `icount`. If `vals` is already
! allocated with another size, the routine deallocates it first.
!
! The dataset must exist, have rank 1 and contain the slab. If not,
! nothing is read, and `vals` has size 0. In DEBUG mode, the routine
! raises an error in that case.
!
! Changes:
!   - 2026-12-15: `vals` has size 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab_test_1.F90)
!
! See also: [[obj_readslab_d1]], [[obj_Append_u1]]

INTERFACE
  MODULE SUBROUTINE obj_readslab_u1(obj, dsetname, istart, icount, vals)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first value to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of values to read
    INTEGER(INT8), ALLOCATABLE, TARGET, INTENT(INOUT) :: vals(:)
    !! values read, `SIZE(vals) = icount`
  END SUBROUTINE obj_readslab_u1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab_@AppendMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Read a slab of a rank-1 real dataset into a buffer
!
! Reads `icount` values from the dataset `dsetname` into `vals(1:icount)`.
! The first value read is at the zero-based index `istart`.
!
! Unlike [[obj_readslab_d1]], this routine does not allocate `vals`. The
! caller provides the buffer. The routine does not change the entries of
! `vals` after `icount`, so `vals` can be larger than the slab.
!
! `vals` can also be a contiguous section of an array, for example
! the row `vals(1, :)` of an array of shape `(1, n)`. For a section that
! is not contiguous, the compiler copies the data in and out.
!
! The dataset must exist, have rank 1 and contain the slab. If not,
! nothing is read, and the returned size is 0. In DEBUG mode, the routine
! raises an error in that case. It also raises an error if
! `SIZE(vals) < icount`.
!
! Changes:
!   - 2026-12-15: The returned size is 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
! - [test 2](|classes|HDF5File/examples/ReadSlab__test_2.F90)
!   with a missing dataset and a slab out of bounds
!
! See also: [[obj_readslab_d1]], [[obj_ReadSlab_d2_]]

INTERFACE
  MODULE SUBROUTINE obj_ReadSlab_d1_(obj, dsetname, istart, icount, &
                                     vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first value to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of values to read
    REAL(DFP), CONTIGUOUS, TARGET, INTENT(INOUT) :: vals(:)
    !! buffer, the routine writes the slab to `vals(1:icount)`
    !! `SIZE(vals) >= icount`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values read: `icount`, or 0 if nothing is read
  END SUBROUTINE obj_ReadSlab_d1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab_@AppendMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Read a slab of a rank-2 real dataset into a buffer
!
! Reads the columns `istart+1` to `istart+icount` of the dataset
! `dsetname` into the caller's buffer `vals`. The index `istart` is
! zero-based.
!
! The routine reads the first dimension whole. Its size in the dataset is
! `nrow`. The routine places the slab in `vals(1:nrow, 1:ncol)`. It does
! not change the other entries of `vals`, so `vals` can be larger than the
! slab in both dimensions.
!
! Unlike [[obj_readslab_d2]], this routine does not allocate `vals`.
!
! The dataset must exist, have rank 2 and contain the slab. If not,
! nothing is read, and the returned size is 0. In DEBUG mode, the routine
! raises an error in that case. It also raises an error if
! `SIZE(vals, 1) < nrow` or `SIZE(vals, 2) < icount`.
!
! Changes:
!   - 2026-12-15: The returned size is 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
! - [test 2](|classes|HDF5File/examples/ReadSlab__test_2.F90)
!   with a missing dataset and a slab out of bounds
!
! See also: [[obj_ReadSlab_d1_]], [[obj_readslab_d2]]

INTERFACE
  MODULE SUBROUTINE obj_ReadSlab_d2_(obj, dsetname, istart, icount, &
                                     vals, nrow, ncol)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first column to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of columns to read
    REAL(DFP), CONTIGUOUS, TARGET, INTENT(INOUT) :: vals(:, :)
    !! buffer, the routine writes the slab to `vals(1:nrow, 1:ncol)`
    !! `SIZE(vals, 2) >= icount`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows read, the size of the first dimension of the dataset
    !! 0 if nothing is read
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns read: `icount`, or 0 if nothing is read
  END SUBROUTINE obj_ReadSlab_d2_
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab_@AppendMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Read a slab of a rank-1 integer dataset into a buffer
!
! Reads the entries `istart+1` to `istart+icount` of the dataset
! `dsetname` into the caller's buffer `vals`. The index `istart` is
! zero-based.
!
! The routine places the slab in `vals(1:icount)`. It does not change
! the other entries of `vals` and does not allocate `vals`.
!
! The dataset must exist, have rank 1 and contain the slab. If not,
! nothing is read, and the returned size is 0. In DEBUG mode, the routine
! raises an error in that case. It also raises an error if
! `SIZE(vals) < icount`.
!
! Changes:
!   - 2026-12-15: The returned size is 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
! - [test 2](|classes|HDF5File/examples/ReadSlab__test_2.F90)
!   with a missing dataset and a slab out of bounds
!
! See also: [[obj_ReadSlab_d1_]], [[obj_ReadSlab_n2_]],
! [[obj_ReadSlab_u1_]]

INTERFACE
  MODULE SUBROUTINE obj_ReadSlab_n1_(obj, dsetname, istart, icount, &
                                     vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first value to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of values to read
    INTEGER(I4B), CONTIGUOUS, TARGET, INTENT(INOUT) :: vals(:)
    !! buffer, the routine writes the slab to `vals(1:icount)`
    !! `SIZE(vals) >= icount`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values read: `icount`, or 0 if nothing is read
  END SUBROUTINE obj_ReadSlab_n1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab_@AppendMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Read a slab of a rank-2 integer dataset into a buffer
!
! Reads the columns `istart+1` to `istart+icount` of the dataset
! `dsetname` into the caller's buffer `vals`. The index `istart` is
! zero-based.
!
! The routine reads the first dimension whole. Its size in the dataset is
! `nrow`. The routine places the slab in `vals(1:nrow, 1:ncol)`. It does
! not change the other entries of `vals`, so `vals` can be larger than the
! slab in both dimensions.
!
! Unlike [[obj_readslab_d2]], this routine does not allocate `vals`.
!
! The dataset must exist, have rank 2 and contain the slab. If not,
! nothing is read, and the returned size is 0. In DEBUG mode, the routine
! raises an error in that case. It also raises an error if
! `SIZE(vals, 1) < nrow` or `SIZE(vals, 2) < icount`.
!
! Changes:
!   - 2026-12-15: The returned size is 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
! - [test 2](|classes|HDF5File/examples/ReadSlab__test_2.F90)
!   with a missing dataset and a slab out of bounds
!
! See also: [[obj_ReadSlab_d2_]], [[obj_ReadSlab_n1_]],
! [[obj_readslab_d2]]

INTERFACE
  MODULE SUBROUTINE obj_ReadSlab_n2_(obj, dsetname, istart, icount, &
                                     vals, nrow, ncol)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first column to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of columns to read
    INTEGER(I4B), CONTIGUOUS, TARGET, INTENT(INOUT) :: vals(:, :)
    !! buffer, the routine writes the slab to `vals(1:nrow, 1:ncol)`
    !! `SIZE(vals, 2) >= icount`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows read, the size of the first dimension of the dataset
    !! 0 if nothing is read
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns read: `icount`, or 0 if nothing is read
  END SUBROUTINE obj_ReadSlab_n2_
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ReadSlab_@AppendMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Read a slab of a rank-1 8-bit integer dataset into a buffer
!
! Reads the entries `istart+1` to `istart+icount` of the dataset
! `dsetname` into the caller's buffer `vals`. The index `istart` is
! zero-based. The buffer holds 8-bit integers, as written by
! [[obj_Append_u1]].
!
! The routine places the slab in `vals(1:icount)`. It does not change
! the other entries of `vals` and does not allocate `vals`.
!
! The dataset must exist, have rank 1 and contain the slab. If not,
! nothing is read, and the returned size is 0. In DEBUG mode, the routine
! raises an error in that case. It also raises an error if
! `SIZE(vals) < icount`.
!
! Changes:
!   - 2026-12-15: The returned size is 0 if nothing is read
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/ReadSlab__test_1.F90)
! - [test 2](|classes|HDF5File/examples/ReadSlab__test_2.F90)
!   with a missing dataset and a slab out of bounds
!
! See also: [[obj_ReadSlab_d1_]], [[obj_ReadSlab_n1_]]

INTERFACE
  MODULE SUBROUTINE obj_ReadSlab_u1_(obj, dsetname, istart, icount, &
                                     vals, tsize)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B), INTENT(IN) :: istart
    !! zero-based index of the first value to read
    INTEGER(I4B), INTENT(IN) :: icount
    !! number of values to read
    INTEGER(INT8), CONTIGUOUS, TARGET, INTENT(INOUT) :: vals(:)
    !! buffer, the routine writes the slab to `vals(1:icount)`
    !! `SIZE(vals) >= icount`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values read: `icount`, or 0 if nothing is read
  END SUBROUTINE obj_ReadSlab_u1_
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetExtent@AppendMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Size of the last (Fortran) dimension of a dataset
!
! Returns the size of the last Fortran dimension of the dataset
! `dsetname`. For a vector this is its length. For a matrix this is the
! number of columns.
!
! For an extendable dataset written by `Append`, this is the number of
! entries appended so far.
!
! The function returns 1 for a scalar dataset. It returns 0 if the
! dataset does not exist.
!
! Returns:
!   ans : INTEGER(I4B) - size of the last dimension
!
! Examples
!
! - [test 1](|classes|HDF5File/examples/GetExtent_test_1.F90)
!
! See also: [[obj_Append_d1]]

INTERFACE
  MODULE FUNCTION obj_GetExtent(obj, dsetname) RESULT(ans)
    CLASS(HDF5File_), INTENT(INOUT) :: obj
    !! HDF5 file object
    CHARACTER(LEN=*), INTENT(IN) :: dsetname
    !! path of the dataset
    INTEGER(I4B) :: ans
    !! size of the last dimension
  END FUNCTION obj_GetExtent
END INTERFACE

END MODULE HDF5File_Class
