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

!> author: Shion Shimizu and Vikas Sharma
! date: 2026-10-24
! summary: Reader and writer of VTKHDF (UnstructuredGrid) files
!
! VTKHDF is a VTK file format based on HDF5. ParaView can open it
! from VTK version 9.3. See
! https://docs.vtk.org/en/latest/vtk_file_formats/vtkhdf_file_format/
!
! This module writes and reads unstructured grids with point data,
! cell data and field data. It supports time series.
!
! `VtkHDF5File_` extends `HDF5File_`. You can therefore use all the
! methods of `HDF5File_` to write more data in the same file.

MODULE VtkHDF5File_Class
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE HDF5File_Class, ONLY: HDF5ChunkPolicy_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: VtkHDF5File_
PUBLIC :: VtkHDF5FilePointer_

!----------------------------------------------------------------------------
!                                                              VtkDataArray_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-27
! summary: Record of a data array written in a VTKHDF file
!
! The location `loc` and the name identify a data array.
!
! The record keeps two items.
!
! 1. The offset and the size of the latest data of the array. The
!    method `RegisterArray` sets them.
! 2. The number of steps written in the `Steps` group for the array.
!    The method [[VtkHDF5File_:EndTimeStep]] sets it.
!
! With this record, `EndTimeStep` does not need to read the extent of
! the datasets.

TYPE :: VtkDataArray_
  TYPE(String) :: name
  !! name of data array
  INTEGER(I4B) :: loc = 0
  !! location: 1 for `PointData`, 2 for `CellData`, 3 for `FieldData`
  INTEGER(I4B) :: offset = 0
  !! offset (in tuples) of the latest data in the dataset
  INTEGER(I4B) :: ncomp = 0
  !! number of components of the latest data
  INTEGER(I4B) :: ntuples = 0
  !! number of tuples of the latest data
  INTEGER(I4B) :: nStepsWritten = 0
  !! number of steps written in the Steps group for this array
END TYPE VtkDataArray_

!----------------------------------------------------------------------------
!                                                        VtkReadDataArray_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Cached information of a data array for reading
!
! The group, `"PointData"` or `"CellData"`, and the name identify a
! data array.
!
! The first call of [[VtkHDF5File_:ReadPointData]] or
! [[VtkHDF5File_:ReadCellData]] for the array makes the entry. The entry
! keeps the rank of the dataset and the offsets of all the steps. The
! next reads then do not open these datasets again.

TYPE :: VtkReadDataArray_
  TYPE(String) :: group
  !! `"PointData"` or `"CellData"`
  TYPE(String) :: name
  !! name of data array
  INTEGER(I4B) :: RANK = 0
  !! rank of the dataset, 1 or 2
  LOGICAL(LGT) :: hasOffsets = .FALSE.
  !! true if the dataset of offsets of this array exists in `Steps`
  INTEGER(I4B), ALLOCATABLE :: offsets(:)
  !! `offsets(k)` is the offset, in tuples, of the data in step `k`.
  !! It has a meaning when `hasOffsets` is true.
END TYPE VtkReadDataArray_

!----------------------------------------------------------------------------
!                                                            VtkReadCache_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Cache of the Steps group and of the parts for reading
!
! The read methods need a few values of the `Steps` group and of the
! `NumberOf*` datasets in each call. These are
! [[VtkHDF5File_:GetTotalSteps]], [[VtkHDF5File_:GetTimeValues]],
! [[VtkHDF5File_:ReadMesh]], [[VtkHDF5File_:ReadPointData]] and
! [[VtkHDF5File_:ReadCellData]].
!
! These datasets are small, with one value per step or per part. The
! first read call reads them once and keeps them here. A later read of
! a step then reads the grid or the data of that step, nothing more.
!
! The methods `WriteUnstructuredGrid`, `EndTimeStep` and `DEALLOCATE`
! reset the cache, so `isSet` becomes false. The next read call loads
! it again.

TYPE :: VtkReadCache_
  LOGICAL(LGT) :: isSet = .FALSE.
  !! true when the cache holds the data
  INTEGER(I4B) :: nSteps = 0
  !! `NSteps` attribute of the Steps group, 0 if there are no steps
  REAL(DFP), ALLOCATABLE :: times(:)
  !! Steps/Values, `SIZE(times) = nSteps`
  INTEGER(I4B), ALLOCATABLE :: partOffsets(:)
  !! Steps/PartOffsets, `SIZE = nSteps`
  INTEGER(I4B), ALLOCATABLE :: pointOffsets(:)
  !! Steps/PointOffsets, `SIZE = nSteps`
  INTEGER(I4B), ALLOCATABLE :: cellOffsets(:)
  !! Steps/CellOffsets, `SIZE = nSteps`
  INTEGER(I4B), ALLOCATABLE :: connOffsets(:)
  !! Steps/ConnectivityIdOffsets, `SIZE = nSteps`
  INTEGER(I4B), ALLOCATABLE :: nPoints(:)
  !! NumberOfPoints, SIZE = number of parts
  INTEGER(I4B), ALLOCATABLE :: nCells(:)
  !! NumberOfCells, SIZE = number of parts
  INTEGER(I4B), ALLOCATABLE :: nIds(:)
  !! NumberOfConnectivityIds, SIZE = number of parts
  INTEGER(I4B) :: nArrays = 0
  !! number of data arrays in the cache
  TYPE(VtkReadDataArray_), ALLOCATABLE :: arrays(:)
  !! data arrays read so far. The range `arrays(1:nArrays)` holds data.
  !! `SIZE(arrays)` is the capacity. It doubles when the array is full.
END TYPE VtkReadCache_

!----------------------------------------------------------------------------
!                                                             VtkOutputOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Output options of a VTKHDF file read from toml
!
! The method [[VtkHDF5File_:ImportFromToml]] sets the options.
! [[VtkHDF5File_:InitiateVTKHDF5]] uses them for its absent arguments.
! Closing the file does not change them.

TYPE :: VtkOutputOpt_
  TYPE(String) :: filename
  !! path of the file, empty if not imported
  LOGICAL(LGT) :: isTransient = .FALSE.
  !! write time steps
  INTEGER(I4B) :: frequency = 1
  !! write every frequency steps
  LOGICAL(LGT) :: hasZlib = .FALSE.
  !! true if the toml table has the key `zlib`
  INTEGER(I4B) :: zlib = -1
  !! gzip compression level. It has a meaning when `hasZlib` is true.
END TYPE VtkOutputOpt_

!----------------------------------------------------------------------------
!                                                               VtkHDF5File_
!----------------------------------------------------------------------------

!> author: Shion Shimizu and Vikas Sharma
! date: 2026-10-24
! summary: VTKHDF file for unstructured grids and time series
!
! The file has the following layout. The shapes in parentheses are
! Fortran shapes. VTK and h5py use C order, so they see the reverse.
!
!```txt
! /VTKHDF                  attrs: Version = [2, 2], Type = UnstructuredGrid
!   NumberOfPoints(nParts), NumberOfCells(nParts),
!   NumberOfConnectivityIds(nParts)
!   Points(3, nPoints), Connectivity(nIds), Offsets(nCells+1),
!   Types(nCells) (uint8)
!   PointData/<name>(nComp, nPoints) or (nPoints)
!   CellData/<name>(nComp, nCells) or (nCells)
!   FieldData/<name>(nComp, nTuples)
!   Steps                  attr: NSteps (only if isTransient)
!     Values(NSteps), PartOffsets(NSteps), NumberOfParts(NSteps),
!     PointOffsets(NSteps), CellOffsets(1, NSteps),
!     ConnectivityIdOffsets(1, NSteps),
!     PointDataOffsets/<name>(NSteps), CellDataOffsets/<name>(NSteps),
!     FieldDataOffsets/<name>(NSteps), FieldDataSizes/<name>(2, NSteps)
!```
!
! All the datasets are extendable, see [[HDF5File_:Append]].
!
! The method `WriteUnstructuredGrid` writes a grid. One grid is one
! part, also called a piece. If the grid does not change, write it
! once and all the steps refer to it. If you call
! `WriteUnstructuredGrid` in a step, the file uses the new grid from
! that step.
!
! The caller makes the grid data: points, connectivity, offsets and VTK
! cell types. For example, [[AbstractMesh_:GetVtkUnstructuredGridData]]
! makes them. The point data are arrays too. For example, the method
! `GetVtkUnstructuredValue` of a field makes them.
!
! To write a time dependent simulation, follow these steps.
!
! 1. Call `ImportFromToml` to read the output options.
! 2. If `IsActive` is true, call `InitiateVTKHDF5` with mode `"NEW"`. It
!    uses the imported options. Then call `WriteUnstructuredGrid`.
! 3. In each time step, call `BeginTimeStep`. If `IsOutputStep` is
!    true, call `WritePointData`, `WriteCellData` or `WriteFieldData`.
!    Then call `EndTimeStep`.
! 4. At the end, call `DEALLOCATE`.
!
! To read a file, call `InitiateVTKHDF5` in read mode. Then call
! `GetTotalSteps`, `GetTimeValues`, `ReadMesh`, `ReadPointData` and
! `ReadCellData`. The docblock of each method links to its tests.

TYPE, EXTENDS(HDF5File_) :: VtkHDF5File_
  PRIVATE
  LOGICAL(LGT) :: isRequested = math%no
  !! true if the user requested output (`ImportFromToml`)
  TYPE(VtkOutputOpt_) :: opt
  !! options from `ImportFromToml`, used by `InitiateVTKHDF5`
  LOGICAL(LGT) :: isTransient = math%no
  !! write time steps (Steps group)
  LOGICAL(LGT) :: isMeshWritten = math%no
  !! true after the file receives a mesh
  LOGICAL(LGT) :: isStepOpen = math%no
  !! true after `BeginTimeStep` and before `EndTimeStep`
  LOGICAL(LGT) :: isSkipped = math%no
  !! true if `frequency` skips the current step
  REAL(DFP) :: stepTime = 0.0_DFP
  !! time of the current step. `EndTimeStep` writes it in the file.
  INTEGER(I4B) :: frequency = 1
  !! write every frequency steps
  INTEGER(I4B) :: stepCounter = 0
  !! number of calls of BeginTimeStep
  INTEGER(I4B) :: nSteps = 0
  !! number of steps written in the file
  INTEGER(I4B) :: nPoints = 0, nCells = 0, nIds = 0
  !! size of the current mesh
  INTEGER(I4B) :: partOffset = 0, pointOffset = 0, cellOffset = 0, &
                  connOffset = 0
  !! offsets of the current mesh in the datasets
  TYPE(String) :: vtkType
  !! name of vtk type
  INTEGER(I4B) :: nArrays = 0
  !! number of data arrays written in the file
  TYPE(VtkDataArray_), ALLOCATABLE :: arrays(:)
  !! data arrays written in the file. The range `arrays(1:nArrays)` holds
  !! data.
  !! `SIZE(arrays)` is the capacity. It doubles when the array is full.
  TYPE(VtkReadCache_) :: readCache
  !! Steps group and parts, read once by the read methods
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateVTKHDF5 => obj_InitiateVTKHDF5
  !! Open a VTKHDF file for writing or reading
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml => obj_ImportFromToml
  !! Import options from toml table [<table>.vtkhdf]
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Close the file and deallocate the data
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: IsActive => obj_IsActive
  !! Returns true if the user asked for output
  PROCEDURE, PUBLIC, PASS(obj) :: IsOutputStep => obj_IsOutputStep
  !! Returns true if the current step needs data output
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalPoints => obj_GetTotalPoints
  !! Number of points of the current mesh
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalCells => obj_GetTotalCells
  !! Number of cells of the current mesh
  PROCEDURE, PUBLIC, PASS(obj) :: WriteUnstructuredGrid => &
    obj_WriteUnstructuredGrid
  !! Write an unstructured grid as a new part
  PROCEDURE, PUBLIC, PASS(obj) :: BeginTimeStep => obj_BeginTimeStep
  !! Start a time step
  PROCEDURE, PUBLIC, PASS(obj) :: EndTimeStep => obj_EndTimeStep
  !! Finish a time step
  PROCEDURE, PASS(obj) :: WritePointData1 => obj_WritePointData1
  !! Write a rank-1 array as point data
  PROCEDURE, PASS(obj) :: WritePointData2 => obj_WritePointData2
  !! Write a rank-2 array as point data
  GENERIC, PUBLIC :: WritePointData => WritePointData1, &
    WritePointData2
  PROCEDURE, PRIVATE, PASS(obj) :: WriteCellData1 => obj_WriteCellData1
  !! Write a rank-1 array as cell data
  PROCEDURE, PRIVATE, PASS(obj) :: WriteCellData2 => obj_WriteCellData2
  !! Write a rank-2 array as cell data
  GENERIC, PUBLIC :: WriteCellData => WriteCellData1, WriteCellData2
  PROCEDURE, PUBLIC, PASS(obj) :: WriteFieldData => obj_WriteFieldData
  !! Write a rank-1 array as field data
  PROCEDURE, PRIVATE, PASS(obj) :: RegisterArray => obj_RegisterArray
  !! Add a data array (if new) and set its latest offset and size
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalSteps => obj_GetTotalSteps
  !! Number of steps in the file
  PROCEDURE, PUBLIC, PASS(obj) :: GetTimeValues => obj_GetTimeValues
  !! Time values of steps
  PROCEDURE, PUBLIC, PASS(obj) :: ReadMesh => obj_ReadMesh
  !! Read the grid of a step
  PROCEDURE, PUBLIC, PASS(obj) :: ReadPointData => obj_ReadPointData
  !! Read point data of a step
  PROCEDURE, PUBLIC, PASS(obj) :: ReadCellData => obj_ReadCellData
  !! Read cell data of a step
END TYPE VtkHDF5File_

!----------------------------------------------------------------------------
!                                                         VtkHDF5FilePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a `VtkHDF5File_` object
!
! This type holds a pointer to a `VtkHDF5File_` object. Use it to make
! an array of pointers to such objects.

TYPE :: VtkHDF5FilePointer_
  CLASS(VtkHDF5File_), POINTER :: ptr => NULL()
  !! pointer to the file object
END TYPE VtkHDF5FilePointer_

!----------------------------------------------------------------------------
!                                      InitiateVTKHDF5@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu and Vikas Sharma
! date: 2026-10-24
! summary: Open a VTKHDF file for writing or reading
!
! Opens a VTKHDF file for writing a new file or reading an existing one.
! The routine first deallocates `obj`. Then it initiates and opens the
! HDF5 file, as in [[HDF5File_:Initiate]].
!
! - Mode `"NEW"` creates the file and truncates an existing one. It
!   writes the root group `/VTKHDF` with the attributes `Version`,
!   set to `[2, 2]`, and `Type`, set to `vtkType`.
! - Mode `"READ"` opens an existing file and reads its `Type`
!   attribute into `obj`. For a transient file, the group
!   `/VTKHDF/Steps` must exist.
! - Modes `"WRITE"` and `"OVERWRITE"` do not work. The routine does not
!   read the steps and data arrays of an existing file. Appending to
!   it would corrupt it.
!
! The only supported `vtkType` is `"UnstructuredGrid"`.
!
! The optional `zlibOpt`, `chunkPolicy`, `libverLow` and `compactBytes`
! set the layout and compression of the datasets, as in
! [[HDF5File_:Initiate]]. The argument `zlibOpt` replaces
! `chunkPolicy%deflateLevel`.
!
! If you called [[obj_ImportFromToml]] before, the absent arguments
! `filename`, `isTransient` and `frequency` take the imported values.
! The routine uses the imported `zlib` if `zlibOpt` and `chunkPolicy` are
! both absent. A present argument always replaces the imported value.
!
! Without imported options, you must give `filename`. The default of
! `isTransient` is then `.FALSE.`, and the default of `frequency` is 1.
!
! @note
! The debug version checks `filename`, `vtkType`, the mode, and the
! `Type` attribute and groups of a file opened for reading. Other builds
! skip these checks.
! @endnote
!
! Changes:
!   - 2026-12-15: `filename` is optional; absent arguments take the
!     options of `ImportFromToml`
!   - 2026-10-26: only modes NEW and READ; vtkType is checked by
!     CheckVtkTypeSupport; zlibOpt is passed to HDF5File_%Initiate
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/InitiateVTKHDF5_test_1.F90)
!
! See also: [[obj_ImportFromToml]], [[obj_Deallocate]],
! [[obj_WriteUnstructuredGrid]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateVTKHDF5(obj, filename, mode, vtkType, &
                                        zlibOpt, chunkPolicy, &
                                        libverLow, compactBytes, &
                                        isTransient, frequency)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(LEN=*), INTENT(IN), OPTIONAL :: filename
    !! path of the file on the file system
    !! default is the value from `ImportFromToml`
    CHARACTER(LEN=*), INTENT(IN) :: mode
    !! access mode: `"NEW"` or `"READ"`
    !! `"NEW"` creates the file and truncates an existing one
    !! `"READ"` opens an existing file
    !! `"WRITE"` and `"OVERWRITE"` are not supported (debug error)
    CHARACTER(LEN=*), INTENT(IN) :: vtkType
    !! VTK data type written in the `Type` attribute of `/VTKHDF`
    !! only `"UnstructuredGrid"` is supported
    INTEGER(I4B), INTENT(IN), OPTIONAL :: zlibOpt
    !! gzip compression level [0-9], -1 for no compression;
    !! replaces `chunkPolicy%deflateLevel`
    TYPE(HDF5ChunkPolicy_), INTENT(IN), OPTIONAL :: chunkPolicy
    !! layout and compression settings; default values if absent
    INTEGER(I4B), INTENT(IN), OPTIONAL :: libverLow
    !! lower bound of the file format version of a new file
    !! one of 0 (library default), 18, 110 (default), 112, 114, 200
    INTEGER(INT64), INTENT(IN), OPTIONAL :: compactBytes
    !! datasets with less data use the compact layout; default 4096
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isTransient
    !! write time steps
    !! default is the value from `ImportFromToml`, else `.FALSE.`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: frequency
    !! write every frequency steps
    !! default is the value from `ImportFromToml`, else 1
  END SUBROUTINE obj_InitiateVTKHDF5
END INTERFACE

!----------------------------------------------------------------------------
!                                              ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu and Vikas Sharma
! date: 2026-10-24
! summary: Import VTKHDF output options from toml
!
! Reads the VTKHDF output options from the subtable `vtkhdf` of `table`,
! for example `kernel.vtkhdf`.
!
!```toml
![kernel.vtkhdf]
!isActive = true
!filename = "./results/result.vtkhdf"
!isTransient = true
!frequency = 1
!zlib = -1
!```
!
! All keys are optional.
!
! - `isActive` requests output, see [[obj_IsActive]]. The default is true.
! - `filename` is the path of the file. The default is
!   `"./result.vtkhdf"`.
! - `isTransient` tells whether to write time steps. The default is true.
! - `frequency` is the number of steps from one output to the next. The
!   default is 1. The routine replaces a smaller value by 1.
! - `zlib` is the gzip compression level, 0 to 9. The value -1 means no
!   compression. The default is the level of `HDF5ChunkPolicy_`.
!
! If `table` has no subtable `vtkhdf`, the routine does not request
! output. Each call replaces all the options of an earlier call.
!
! The routine does not open the file. Call [[obj_InitiateVTKHDF5]]
! for that. It uses the options for its absent arguments.
!
! Changes:
!   - 2026-12-15: the routine reads the options
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|VtkHDF5File/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_InitiateVTKHDF5]], [[obj_IsActive]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml(obj, table)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    TYPE(toml_table), INTENT(INOUT) :: table
    !! parent toml table, which holds the subtable `vtkhdf`
  END SUBROUTINE obj_ImportFromToml
END INTERFACE

!----------------------------------------------------------------------------
!                                           Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Close the file and deallocate the data
!
! Closes the file and resets the state of the file.
! It clears the step counter, the grid sizes, the list of data arrays,
! `isTransient`, `frequency` and the VTK type.
!
! The routine keeps the options from [[obj_ImportFromToml]]. The next call
! of [[obj_InitiateVTKHDF5]] can use them again.
!
! If `Delete` is true, the file is also removed from the file system.
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/Deallocate_test_1.F90)
!
! See also: [[obj_InitiateVTKHDF5]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj, Delete)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: Delete
    !! if true, delete the file; passed to `HDF5File_%Deallocate`
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                              Display@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Display the content of VtkHDF5File_
!
! Prints `msg`, then the state of the file.
! If the file is not initiated, it prints a "not initiated" line only.
! Otherwise, it prints these items.
!
! - the VTK type, and whether output is requested
! - whether the file is transient, and the output frequency
! - the number of points, cells and connectivity ids of the latest grid
! - the step counter, the number of steps and the number of data arrays
! - the name of each data array
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/Display_test_1.F90)
!
! See also: [[obj_InitiateVTKHDF5]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the state
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is the standard output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                             IsActive@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Returns true if VTKHDF output is requested
!
! Tells whether the user requested VTKHDF output.
! The flag is `.FALSE.` for a new object.
! Only [[obj_ImportFromToml]] sets it, from the key `isActive`.
! Opening or closing the file does not change it.
!
! Changes:
!   - 2026-12-15: `ImportFromToml` sets the flag
!
! Returns:
!   ans : LOGICAL(LGT) - output is requested
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/IsActive_test_1.F90)
! - [test 2](|classes|VtkHDF5File/examples/ImportFromToml_test_2.F90)
!
! See also: [[obj_ImportFromToml]]

INTERFACE
  MODULE FUNCTION obj_IsActive(obj) RESULT(ans)
    CLASS(VtkHDF5File_), INTENT(IN) :: obj
    !! VTKHDF file
    LOGICAL(LGT) :: ans
    !! output is requested
  END FUNCTION obj_IsActive
END INTERFACE

!----------------------------------------------------------------------------
!                                           IsOutputStep@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Returns true if data should be written now
!
! Tells whether the caller should write data now.
! Use it to skip the computation of output data in skipped steps.
!
! - The result is false if the file is not initiated.
! - The result is false if the file is not opened for writing, for
!   example in mode `"READ"`.
! - For a non-transient file, the result is true otherwise.
! - For a transient file, the result is true only between `BeginTimeStep`
!   and `EndTimeStep`, and only if `frequency` does not skip the step.
!
! Changes:
!   - 2026-10-26: false for a file which is not opened for writing
!
! Returns:
!   ans : LOGICAL(LGT) - data should be written
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/IsOutputStep_test_1.F90)
!
! See also: [[obj_InitiateVTKHDF5]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE FUNCTION obj_IsOutputStep(obj) RESULT(ans)
    CLASS(VtkHDF5File_), INTENT(IN) :: obj
    !! VTKHDF file
    LOGICAL(LGT) :: ans
    !! data should be written
  END FUNCTION obj_IsOutputStep
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalPoints@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Number of points of the current mesh
!
! Returns the number of points of the latest grid written to the file.
! This is also the size of each point data array.
! The value is 0 before the first grid is written.
!
! Returns:
!   ans : INTEGER(I4B) - number of points
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/GetTotalPoints_test_1.F90)
!
! See also: [[obj_GetTotalCells]], [[obj_WriteUnstructuredGrid]]

INTERFACE
  MODULE FUNCTION obj_GetTotalPoints(obj) RESULT(ans)
    CLASS(VtkHDF5File_), INTENT(IN) :: obj
    !! VTKHDF file
    INTEGER(I4B) :: ans
    !! number of points
  END FUNCTION obj_GetTotalPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetTotalCells@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Number of cells of the current mesh
!
! Returns the number of cells of the latest grid written to the file.
! This is also the size of each cell data array.
! The value is 0 before the first grid is written.
!
! Returns:
!   ans : INTEGER(I4B) - number of cells
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/GetTotalCells_test_1.F90)
!
! See also: [[obj_GetTotalPoints]], [[obj_WriteUnstructuredGrid]]

INTERFACE
  MODULE FUNCTION obj_GetTotalCells(obj) RESULT(ans)
    CLASS(VtkHDF5File_), INTENT(IN) :: obj
    !! VTKHDF file
    INTEGER(I4B) :: ans
    !! number of cells
  END FUNCTION obj_GetTotalCells
END INTERFACE

!----------------------------------------------------------------------------
!                                          WriteUnstructuredGrid@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-26
! summary: Write an unstructured grid as a new part
!
! Writes an unstructured grid to the file as a new part (piece).
! The grid is appended to the datasets `Points`, `Connectivity`,
! `Offsets` and `Types` of the group `/VTKHDF`.
! Its sizes are appended to `NumberOfPoints`, `NumberOfCells` and
! `NumberOfConnectivityIds`.
!
! The file remembers the offsets of the new part. Point data and cell
! data written after this call refer to this grid.
!
! You can get the grid data from
! [[AbstractMesh_:GetVtkUnstructuredGridData]] for the linear grid of a
! mesh. For the Lagrange grid of a field, use
! [[AbstractNodeField_:GetVtkUnstructuredGridData]].
!
! In a non-transient file, call it once. In a transient file, call it
! before the first `BeginTimeStep` to use one grid for all steps.
!
! For a moving or adaptive mesh, call it inside a step. The grid is then
! used from the current step. In a step skipped by `frequency`, the grid
! is still written and is used from the next output step.
!
! If the new grid has another number of points or cells, write all point
! or cell data again in that step. See [[obj_EndTimeStep]].
!
! The debug version checks these conditions.
!
! 1. The file is initiated for writing.
! 2. `SIZE(points, 1)` is 3.
! 3. `SIZE(offsets)` is `SIZE(types) + 1`, and `offsets(1)` is 0.
! 4. `offsets` does not decrease.
! 5. `offsets(nCells + 1)` is `SIZE(connectivity)`.
! 6. The ids in `connectivity` lie in `[0, nPoints - 1]`.
!
! Changes:
!   - 2026-10-28: debug checks of the grid data
!
! Formula:
!
! The point ids of cell \(i\) are
!
! $$ \text{connectivity}(\text{offsets}(i)+1:\text{offsets}(i+1)) $$
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/WriteUnstructuredGrid_test_1.F90)
! - [test 2](|classes|VtkHDF5File/examples/WriteUnstructuredGrid_test_2.F90)
! - [test 3](|classes|VtkHDF5File/examples/WriteUnstructuredGrid_test_3.F90)
! - [test 4](|classes|VtkHDF5File/examples/WriteUnstructuredGrid_test_4.F90)
!
! See also: [[obj_WritePointData1]], [[obj_WriteCellData1]],
! [[obj_WriteFieldData]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_WriteUnstructuredGrid(obj, points, connectivity, &
                                              offsets, types)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    REAL(DFP), INTENT(IN) :: points(:, :)
    !! coordinates of the points, shape `(3, nPoints)`
    INTEGER(I4B), INTENT(IN) :: connectivity(:)
    !! zero based point ids of all cells
    !! `SIZE(connectivity) = offsets(nCells + 1)`
    INTEGER(I4B), INTENT(IN) :: offsets(:)
    !! offsets of the cells in `connectivity`
    !! `SIZE(offsets) = nCells + 1`, and `offsets(1) = 0`
    INTEGER(INT8), INTENT(IN) :: types(:)
    !! VTK cell types, `SIZE(types) = nCells`
  END SUBROUTINE obj_WriteUnstructuredGrid
END INTERFACE

!----------------------------------------------------------------------------
!                                                  BeginTimeStep@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Start a time step
!
! Starts a new time step of a transient file.
! Call it before writing the data of the step, and call
! [[obj_EndTimeStep]] when the step is complete.
!
! 1. The step counter increases by one.
! 2. If `MOD(counter - 1, frequency)` is not zero, the step is skipped.
!    The write methods then do nothing until `EndTimeStep`.
! 3. Otherwise, the routine keeps `time` in `obj`. `EndTimeStep` writes it.
!
! If the file is closed before `EndTimeStep`, the file does not contain
! the step. The completed steps remain readable.
!
! The routine does nothing if the file is not initiated or is not
! transient.
!
! @note
! Call `EndTimeStep` before the next `BeginTimeStep`. The debug version
! checks this.
! @endnote
!
! Changes:
!   - 2026-12-15: `EndTimeStep` writes the time in `Steps/Values`
!   - 2026-10-28: example uses WriteUnstructuredGrid
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/BeginTimeStep_test_1.F90)
! - [test 2](|classes|VtkHDF5File/examples/BeginTimeStep_test_2.F90)
! - [test 3](|classes|VtkHDF5File/examples/BeginTimeStep_test_3.F90)
!
! See also: [[obj_EndTimeStep]], [[obj_IsOutputStep]]

INTERFACE
  MODULE SUBROUTINE obj_BeginTimeStep(obj, time)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    REAL(DFP), INTENT(IN) :: time
    !! time value of the step
  END SUBROUTINE obj_BeginTimeStep
END INTERFACE

!----------------------------------------------------------------------------
!                                                    EndTimeStep@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Finish a time step
!
! Closes the step opened by [[obj_BeginTimeStep]].
! It appends the time of the step to the dataset `Steps/Values`.
! It also appends the offsets of the current grid and of all data arrays
! to the `Steps` group. At the end, it updates the `NSteps` attribute.
! You can therefore read the file after each call.
!
! A data array not written in the step refers to its latest data.
! An array written for the first time has offset zero in the previous
! steps.
!
! If `frequency` skips the step, the routine only closes it.
! It does nothing if the file is not initiated or is not transient.
!
! @warning
! If the number of points changes, write all point data again before you
! call this routine. If the number of cells changes, write all cell data
! again. Otherwise the step refers to data of the old grid, and a reader
! gets wrong values. The debug version raises an error for each such
! array.
! @endwarning
!
! Changes:
!   - 2026-12-15: the routine writes the time of the step; debug check of
!     the size of point and cell data
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/EndTimeStep_test_1.F90)
! - [test 2](|classes|VtkHDF5File/examples/EndTimeStep_test_2.F90)
!
! See also: [[obj_BeginTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_EndTimeStep(obj)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
  END SUBROUTINE obj_EndTimeStep
END INTERFACE

!----------------------------------------------------------------------------
!                                             WritePointData@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Write a rank-1 array as point data (one component)
!
! Writes `VALUE`, where `VALUE(j)` is the value at the j-th point of
! the current grid.
! The routine appends the data to `/VTKHDF/PointData/<name>`.
!
! In a transient file, call it between [[obj_BeginTimeStep]] and
! [[obj_EndTimeStep]]. A step that `frequency` skips writes nothing.
!
! In the debug version, the routine raises an error in these cases.
!
! 1. The file is not opened with mode `NEW`.
! 2. You did not write a grid. See [[obj_WriteUnstructuredGrid]].
! 3. The file is transient and no step is open.
! 4. `SIZE(VALUE)` differs from the number of points.
!
! Changes:
!   - 2026-10-27: checks moved to DEBUG mode
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/WritePointData_test_1.F90)
!
! See also: [[obj_WritePointData2]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_WritePointData1(obj, name, VALUE)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values at points
    !! `SIZE(VALUE)` equals the number of points
  END SUBROUTINE obj_WritePointData1
END INTERFACE

!----------------------------------------------------------------------------
!                                               WritePointData@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Write a rank-2 array as point data (multiple components)
!
! Writes `VALUE`, where `VALUE(i, j)` is the i-th component at the j-th
! point of the current grid.
! The routine appends the data to `/VTKHDF/PointData/<name>`.
!
! In a transient file, call it between [[obj_BeginTimeStep]] and
! [[obj_EndTimeStep]]. A step that `frequency` skips writes nothing.
!
! In the debug version, the routine raises an error in these cases.
!
! 1. The file is not opened with mode `NEW`.
! 2. You did not write a grid. See [[obj_WriteUnstructuredGrid]].
! 3. The file is transient and no step is open.
! 4. `SIZE(VALUE, 2)` differs from the number of points.
!
! Changes:
!   - 2026-10-27: checks moved to DEBUG mode
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/WritePointData_test_1.F90)
!
! See also: [[obj_WritePointData1]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_WritePointData2(obj, name, VALUE)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values at points, one column per point
    !! `SIZE(VALUE, 2)` equals the number of points
  END SUBROUTINE obj_WritePointData2
END INTERFACE

!----------------------------------------------------------------------------
!                                              WriteCellData@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Write a rank-1 array as cell data (one component)
!
! Writes `vals`, where `vals(j)` is the value at the j-th cell of the
! current grid. Cells follow the order of the grid.
! The routine appends the data to `/VTKHDF/CellData/<name>`.
!
! In a transient file, call it between [[obj_BeginTimeStep]] and
! [[obj_EndTimeStep]]. A step that `frequency` skips writes nothing.
!
! In the debug version, the routine raises an error in these cases.
!
! 1. The file is not opened with mode `NEW`.
! 2. You did not write a grid. See [[obj_WriteUnstructuredGrid]].
! 3. The file is transient and no step is open.
! 4. `SIZE(vals)` differs from the number of cells.
!
! Changes:
!   - 2026-10-27: checks moved to DEBUG mode
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/WriteCellData_test_1.F90)
!
! See also: [[obj_WriteCellData2]], [[obj_WritePointData1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteCellData1(obj, name, vals)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values at cells
    !! `SIZE(vals)` equals the number of cells
  END SUBROUTINE obj_WriteCellData1
END INTERFACE

!----------------------------------------------------------------------------
!                                              WriteCellData@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Write a rank-2 array as cell data (multiple components)
!
! Writes `vals`, where `vals(i, j)` is the i-th component at the j-th
! cell of the current grid.
! The routine appends the data to `/VTKHDF/CellData/<name>`.
!
! In a transient file, call it between [[obj_BeginTimeStep]] and
! [[obj_EndTimeStep]]. A step that `frequency` skips writes nothing.
!
! In the debug version, the routine raises an error in these cases.
!
! 1. The file is not opened with mode `NEW`.
! 2. You did not write a grid. See [[obj_WriteUnstructuredGrid]].
! 3. The file is transient and no step is open.
! 4. `SIZE(vals, 2)` differs from the number of cells.
!
! Changes:
!   - 2026-10-27: checks moved to DEBUG mode
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/WriteCellData_test_1.F90)
!
! See also: [[obj_WriteCellData1]], [[obj_WritePointData2]]

INTERFACE
  MODULE SUBROUTINE obj_WriteCellData2(obj, name, vals)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    REAL(DFP), INTENT(IN) :: vals(:, :)
    !! values at cells, one column per cell
    !! `SIZE(vals, 2)` equals the number of cells
  END SUBROUTINE obj_WriteCellData2
END INTERFACE

!----------------------------------------------------------------------------
!                                             WriteFieldData@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Write a rank-1 array as field data (one tuple)
!
! Field data are global values that belong to neither points nor
! cells, for example an energy or an iteration count.
! The routine writes `vals` as one tuple with `SIZE(vals)` components.
! The routine appends the data to `/VTKHDF/FieldData/<name>`.
!
! The first call for a `name` fixes the number of components. All later
! calls for this `name` must use the same `SIZE(vals)`. To write data of
! another size, use another `name`.
!
! In a transient file, [[obj_EndTimeStep]] saves the number of components
! and tuples in `Steps/FieldDataSizes/<name>`.
!
! In a transient file, call it between [[obj_BeginTimeStep]] and
! [[obj_EndTimeStep]]. A step that `frequency` skips writes nothing.
!
! In the debug version, the routine raises an error in these cases.
!
! 1. The file is not opened with mode `NEW`.
! 2. You did not write a grid. See [[obj_WriteUnstructuredGrid]].
! 3. The file is transient and no step is open.
! 4. `SIZE(vals)` differs from the first call for `name`. The routine
!    then writes nothing, and the array keeps its latest data.
!
! Changes:
!   - 2026-12-15: the first call fixes the number of components; debug
!     check of `SIZE(vals)`
!   - 2026-10-27: checks moved to DEBUG mode
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/WriteFieldData_test_1.F90)
! - [test 2](|classes|VtkHDF5File/examples/WriteFieldData_test_2.F90)
!
! See also: [[obj_WritePointData2]]

INTERFACE
  MODULE SUBROUTINE obj_WriteFieldData(obj, name, vals)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    REAL(DFP), INTENT(IN) :: vals(:)
    !! values of the components
    !! `SIZE(vals)` is the same in all calls for `name`
  END SUBROUTINE obj_WriteFieldData
END INTERFACE

!----------------------------------------------------------------------------
!                                               RegisterArray@WriteMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Add a data array (if new) and set its latest offset and size
!
! Records the latest data written for one data array.
! The write methods of point, cell and field data call it after they
! append the data. Users do not need to call it.
!
! The location `loc` and the `name` together identify an array.
!
! 1. If the array has no entry yet, the routine adds one to
!    `obj%arrays`.
! 2. It stores `offset`, `ncomp` and `ntuples` as the latest data of
!    the array.
!
! [[obj_EndTimeStep]] uses these entries to append the offsets of all
! data arrays to the `Steps` group.
!
! Changes:
!   - 2026-10-27: type-bound procedure (was a private subroutine);
!     records in `VtkDataArray_`, capacity doubling
!
! See also: [[obj_WritePointData1]], [[obj_EndTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_RegisterArray(obj, loc, name, offset, ncomp, &
                                      ntuples)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    INTEGER(I4B), INTENT(IN) :: loc
    !! location of the array: 1: PointData, 2: CellData, 3: FieldData
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    INTEGER(I4B), INTENT(IN) :: offset
    !! offset (in tuples) of the latest data in the dataset
    INTEGER(I4B), INTENT(IN) :: ncomp
    !! number of components of the latest data
    INTEGER(I4B), INTENT(IN) :: ntuples
    !! number of tuples of the latest data
  END SUBROUTINE obj_RegisterArray
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalSteps@ReadMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Number of steps in the file
!
! Returns the number of steps stored in the file.
! This is the `NSteps` attribute of the `Steps` group.
! It is zero if the file has no `Steps` group, for example when the
! file is not transient.
!
! Changes:
!   - 2026-10-28: the routine reads the Steps group and the part sizes
!     once and caches them in `VtkReadCache_`
!
! Returns:
!   ans : INTEGER(I4B) - number of steps
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/GetTotalSteps_test_1.F90)
!
! See also: [[obj_GetTimeValues]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE FUNCTION obj_GetTotalSteps(obj) RESULT(ans)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    INTEGER(I4B) :: ans
    !! number of steps
  END FUNCTION obj_GetTotalSteps
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTimeValues@ReadMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Time values of all steps
!
! Reads the time value of every step of the file into `vals`.
! The routine allocates `vals` with one entry per step.
! A file without steps gives an empty array.
!
! Changes:
!   - 2026-10-28: the routine reads the Steps group and the part sizes
!     once and caches them in `VtkReadCache_`
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/GetTimeValues_test_1.F90)
!
! See also: [[obj_GetTotalSteps]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_GetTimeValues(obj, vals)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: vals(:)
    !! time values
    !! SIZE(vals) = NSteps
  END SUBROUTINE obj_GetTimeValues
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ReadMesh@ReadMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read the grid of a step
!
! Reads the points, connectivity, offsets and cell types of one grid.
! The routine allocates each output array.
!
! If `step` is present and the file is transient, it reads the grid
! used in that step. Otherwise it reads the first grid of the file.
!
! @note
! `connectivity` holds zero based point ids, as in the VTKHDF format.
! @endnote
!
! Changes:
!   - 2026-10-28: the routine reads the Steps group and the part sizes
!     once and caches them in `VtkReadCache_`
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/ReadMesh_test_1.F90)
!
! See also: [[obj_WriteUnstructuredGrid]], [[obj_ReadPointData]]

INTERFACE
  MODULE SUBROUTINE obj_ReadMesh(obj, points, connectivity, offsets, &
                                 types, step)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: points(:, :)
    !! coordinates of points, one column per point, 3 rows
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: connectivity(:)
    !! zero based point ids
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: offsets(:)
    !! offsets of cells, one more than the number of cells
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: types(:)
    !! VTK cell types, one per cell
    INTEGER(I4B), INTENT(IN), OPTIONAL :: step
    !! step number, 1 to `NSteps`
    !! if absent, the routine reads the first grid
  END SUBROUTINE obj_ReadMesh
END INTERFACE

!----------------------------------------------------------------------------
!                                               ReadPointData@ReadMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read point data of a step
!
! Reads the point data array `name` of a step into `vals`.
! The array `vals` has one column for each point.
!
! Entry `vals(i, j)` is component `i` at point `j`. A one component
! array gives `SIZE(vals, 1) = 1`.
!
! If `step` is absent, or the file has no steps, the routine reads the
! first data. If the array was not written in the step, the routine
! reads the latest data written before it. This is the usual case for
! static data.
!
! @note
! If you give `step`, it must lie in `[1, NSteps]`. Debug builds
! check this range. Release builds do not.
! @endnote
!
! Changes:
!   - 2026-10-28: the routine reads the Steps group and the part sizes
!     once and caches them (see [[VtkReadCache_]])
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/ReadPointData_test_1.F90)
!
! See also: [[obj_ReadCellData]], [[obj_ReadMesh]], [[obj_BeginTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_ReadPointData(obj, name, vals, step)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! values, shape `(nComp, nPoints)`; reallocated if needed
    INTEGER(I4B), INTENT(IN), OPTIONAL :: step
    !! step number, 1 to `NSteps`
    !! if absent, the routine reads the first data
  END SUBROUTINE obj_ReadPointData
END INTERFACE

!----------------------------------------------------------------------------
!                                                ReadCellData@ReadMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-10-24
! summary: Read cell data of a step
!
! Reads the cell data array `name` of a step into `vals`.
! The array `vals` has one column for each cell.
!
! Entry `vals(i, j)` is component `i` in cell `j`. A one component
! array gives `SIZE(vals, 1) = 1`.
!
! If `step` is absent, or the file has no steps, the routine reads the
! first data. If the array was not written in the step, the routine
! reads the latest data written before it. This is the usual case for
! static data.
!
! The number of cells can differ between steps. The shape of `vals`
! then differs too.
!
! @note
! If you give `step`, it must lie in `[1, NSteps]`. Debug builds
! check this range. Release builds do not.
! @endnote
!
! Changes:
!   - 2026-10-28: the routine reads the Steps group and the part sizes
!     once and caches them (see [[VtkReadCache_]])
!
! Examples
!
! - [test 1](|classes|VtkHDF5File/examples/ReadCellData_test_1.F90)
!
! See also: [[obj_ReadPointData]], [[obj_ReadMesh]]

INTERFACE
  MODULE SUBROUTINE obj_ReadCellData(obj, name, vals, step)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: obj
    !! VTKHDF file
    CHARACTER(*), INTENT(IN) :: name
    !! name of data array
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: vals(:, :)
    !! values, shape `(nComp, nCells)`; reallocated if needed
    INTEGER(I4B), INTENT(IN), OPTIONAL :: step
    !! step number, 1 to `NSteps`
    !! if absent, the routine reads the first data
  END SUBROUTINE obj_ReadCellData
END INTERFACE

END MODULE VtkHDF5File_Class
