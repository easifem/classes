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

MODULE CSVFile_Class
USE GlobalData
USE String_Class
USE BaSetype
USE FortranFile_Class
USE TxtFile_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE

CHARACTER(*), PARAMETER :: hash = "#"
CHARACTER(*), PARAMETER :: comma = ","
CHARACTER(*), PARAMETER :: quote = '"'
CHARACTER(*), PARAMETER :: modName = 'CSVFile_Class'
INTEGER(I4B), PARAMETER :: maxStrLen = 256
INTEGER(I4B), PARAMETER, PUBLIC :: csv_type_string = 1
!! a character string cell
INTEGER(I4B), PARAMETER, PUBLIC :: csv_type_real = 2
!! a `real(wp)` cell
INTEGER(I4B), PARAMETER, PUBLIC :: csv_type_integer = 3
!! an `integer(ip)` cell
INTEGER(I4B), PARAMETER, PUBLIC :: csv_type_logical = 4
!! a logical cell

!----------------------------------------------------------------------------
!                                                                CSVFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-23
! summary: The main class for reading CSV files.
!
! `CSVFile_` extends `TxtFile_`. It reads a CSV file into memory and
! gives access to single cells and whole columns.
! It has no CSV writer of its own; `Write` is the `TxtFile_` one.
!
! A typical read session has these steps.
!
! 1. Call `Initiate` to set the file name and options.
! 2. Open the file.
! 3. Call `Read` to store every cell as a string.
! 4. Call `Get` to convert a cell or a column to a number, a logical
!    value or a string.
!
! @note
! A CSV file is assumed to contain the same number
! of columns in each row. It may optionally contain
! a header row.
! @endnote
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Read_test_1.F90)
! - [test 2](|classes|CSVFile/examples/Get_test_1.F90)
!   with whole columns
!
! See also: [[TxtFile_]]

TYPE, EXTENDS(TxtFile_) :: CSVFile_
  PRIVATE
  INTEGER(I4B) :: nrows = 0
    !! Number of data rows read from the file
  INTEGER(I4B) :: ncols = 0
    !! Number of columns
  INTEGER(I4B) :: chunk_size = MAX_CHUNK_SIZE
    !! Number of entries added each time a vector grows
  TYPE(String), ALLOCATABLE :: header(:), DATA(:, :)
    !! `header` holds the header row.
    !! `DATA` holds the cells, one string per cell.
    !! `SIZE(header) = SIZE(DATA, 2)`.
  INTEGER(I4B) :: headerIndx = 0
    !! Row number of the header row, 0 means no header
  INTEGER(I4B), ALLOCATABLE :: skipRows(:)
    !! Row numbers to skip while reading
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  FINAL :: obj_final

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetCSVFileProperties => &
    & obj_SetCSVFileProperties
  PROCEDURE, PUBLIC, PASS(obj) :: SetSkipRows => &
    & obj_SetSkipRows
  PROCEDURE, PUBLIC, PASS(obj) :: SetHeaderIndx => &
    & obj_SetHeaderIndx

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Getnrows => obj_Getnrows
  PROCEDURE, PUBLIC, PASS(obj) :: Getncols => obj_Getncols
  PROCEDURE, PUBLIC, PASS(obj) :: GetChunkSize => obj_GetChunkSize
  PROCEDURE, PASS(obj) :: GetHeader1 => obj_GetHeader1
  !! Returns all names of the header row
  PROCEDURE, PASS(obj) :: GetHeader2 => obj_GetHeader2
  !! Returns the name of one column of the header row
  GENERIC, PUBLIC :: GetHeader => GetHeader1, GetHeader2
  !! Returns the header row, or one name of it
  PROCEDURE, PUBLIC, PASS(obj) :: GetDataTypes => obj_GetDataTypes
  PROCEDURE, PUBLIC, PASS(obj) :: GetValue => obj_GetValue
  PROCEDURE, PUBLIC, PASS(obj) :: GetColumn => obj_GetColumn
  PROCEDURE, PUBLIC, PASS(obj) :: GetRealColumn1 => obj_GetRealColumn_real32
  PROCEDURE, PUBLIC, PASS(obj) :: GetRealColumn2 => obj_GetRealColumn_real64
  PROCEDURE, PUBLIC, PASS(obj) :: GetRealVectorColumn => &
    obj_GetRealVectorColumn
  PROCEDURE, PUBLIC, PASS(obj) :: GetIntColumn1 => obj_getIntColumn_int8
  PROCEDURE, PUBLIC, PASS(obj) :: GetIntColumn2 => obj_getIntColumn_int16
  PROCEDURE, PUBLIC, PASS(obj) :: GetIntColumn3 => obj_getIntColumn_int32
  PROCEDURE, PUBLIC, PASS(obj) :: GetIntColumn4 => obj_getIntColumn_int64
  PROCEDURE, PUBLIC, PASS(obj) :: GetIntVectorColumn => &
    & obj_GetIntVectorColumn
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringColumn => obj_GetStringColumn
  PROCEDURE, PUBLIC, PASS(obj) :: GetLogicalColumn => obj_GetLogicalColumn
  !!
  GENERIC, PUBLIC :: Get => GetValue, GetRealColumn1, &
    GetRealColumn2, GetIntColumn1, GetIntColumn2, &
    GetIntColumn3, GetIntColumn4, GetStringColumn, &
    GetLogicalColumn, GetIntVectorColumn, GetRealVectorColumn

  ! IO:
  ! @ReadMethods
  PROCEDURE, PUBLIC, PASS(obj) :: csvFileRead => obj_CSVFileRead
  GENERIC, PUBLIC :: READ => csvFileRead
END TYPE CSVFile_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

PUBLIC :: CSVFile_
TYPE(CSVFile_), PUBLIC, PARAMETER :: TypeCSVFile = CSVFile_()

!----------------------------------------------------------------------------
!                                                      CSVFilePointer_
!----------------------------------------------------------------------------

TYPE :: CSVFilePointer_
  CLASS(CSVFile_), POINTER :: ptr => NULL()
END TYPE CSVFilePointer_

PUBLIC :: CSVFilePointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Initiates the CSV file object.
!
! This routine sets the file name and the file options.
! It passes them to the `TxtFile_` initiator.
! It does not open the file and does not read it.
!
! If `separator` is absent, the separator is a comma.
!
! See also: [[TxtFile_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_initiate(obj, filename, unit, status, access, form, &
                   position, action, pad, recl, comment, separator, delimiter)
    CLASS(CSVFile_), INTENT(INOUT) :: obj
    !! CSV file object
    CHARACTER(*), INTENT(IN) :: filename
    !! Name of the file
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
    !! User specified unit number, it should  not be `stdout, stdin, stderr`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: status
    !! OLD, NEW, SCRATCH, REPLACE, UNKNOWN
    !! If UNKNOWN then we use REPLACE
    !! Default is REPLACE
    CHARACTER(*), OPTIONAL, INTENT(IN) :: access
    !! DIRECT, SEQUENTIAL, STREAM
    !! Default is SEQUENTIAL
    CHARACTER(*), OPTIONAL, INTENT(IN) :: form
    !! FORMATTED, UNFORMATTED
    !! Default is FORMATTED
    CHARACTER(*), OPTIONAL, INTENT(IN) :: position
    !! REWIND, APPEND, ASIS
    !! Default is ASIS
    CHARACTER(*), OPTIONAL, INTENT(IN) :: action
    !! READ, WRITE, READWRITE
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pad
    !! YES, NO
    !! Default is YES
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: recl
    !! Record length
    CHARACTER(*), OPTIONAL, INTENT(IN) :: comment
    !! Symbol that starts a comment line
    CHARACTER(*), OPTIONAL, INTENT(IN) :: separator
    !! Symbol that separates the cells, default is a comma
    CHARACTER(*), OPTIONAL, INTENT(IN) :: delimiter
    !! Symbol that delimits strings
  END SUBROUTINE obj_initiate
END INTERFACE

INTERFACE CSVFileInitiate
  MODULE PROCEDURE obj_initiate
END INTERFACE CSVFileInitiate

PUBLIC :: CSVFileInitiate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Releases the file and the data of the CSV file object.
!
! This routine resets the object to its initial state.
! It does the following.
!
! 1. Closes the file, or deletes it if `Delete` is true.
! 2. Sets the number of rows and columns to zero.
! 3. Restores the default CSV properties.
! 4. Frees the header, the data, and the rows to skip.
!
! @note
! `Delete` removes the file from the disk.
! @endnote
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Read_test_1.F90)
!
! See also: [[TxtFile_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj, Delete)
    CLASS(CSVFile_), INTENT(INOUT) :: obj
    !! CSV file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: Delete
    !! If true, the file is deleted. Default is false.
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE CSVFileDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE CSVFileDeallocate

PUBLIC :: CSVFileDeallocate

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `CSVFile_`.
!
! The compiler calls this routine when a `CSVFile_` object is destroyed.
! It calls `Deallocate` on the object.
!
! See also: [[CSVFile_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_final(obj)
    TYPE(CSVFile_), INTENT(INOUT) :: obj
    !! CSV file object
  END SUBROUTINE obj_final
END INTERFACE

!----------------------------------------------------------------------------
!                                                         getnrow@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of data rows.
!
! The count comes from the last `Read`. It is zero before reading.
! Rows that are skipped, and the header row, are not counted.
!
! Returns:
!   ans : INTEGER(I4B) - number of data rows
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Read_test_1.F90)
! - [test 2](|classes|CSVFile/examples/SetHeaderIndx_test_1.F90)
!   with a header row
! - [test 3](|classes|CSVFile/examples/SetSkipRows_test_1.F90)
!   with skipped rows
!
! See also: [[CSVFile_:Getncols]]

INTERFACE
  MODULE PURE FUNCTION obj_getnrows(obj) RESULT(ans)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B) :: ans
    !! Number of data rows
  END FUNCTION obj_getnrows
END INTERFACE

!----------------------------------------------------------------------------
!                                                         getncol@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of columns.
!
! The count comes from the last `Read`. It is zero before reading.
!
! Returns:
!   ans : INTEGER(I4B) - number of columns
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Read_test_1.F90)
! - [test 2](|classes|CSVFile/examples/SetHeaderIndx_test_1.F90)
!   with a header row
!
! See also: [[CSVFile_:Getnrows]]

INTERFACE
  MODULE PURE FUNCTION obj_getncols(obj) RESULT(ans)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B) :: ans
    !! Number of columns
  END FUNCTION obj_getncols
END INTERFACE

!----------------------------------------------------------------------------
!                                                     getChunkSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the chunk size of the CSV file object.
!
! The chunk size is the number of entries added each time a vector
! grows. The default is `MAX_CHUNK_SIZE`.
!
! Returns:
!   ans : INTEGER(I4B) - chunk size
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/SetCSVFileProperties_test_1.F90)
!
! See also: [[CSVFile_:SetCSVFileProperties]]

INTERFACE
  MODULE PURE FUNCTION obj_getChunkSize(obj) RESULT(ans)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B) :: ans
    !! Chunk size
  END FUNCTION obj_getChunkSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetHeader@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Returns all names of the header row.
!
! `Read` stores the row given by `SetHeaderIndx` as the header.
! This routine returns its names, one per column.
! `SIZE(val)` is `Getncols()`.
! If the file has no header, `val` has size zero.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/GetHeader_test_1.F90)
!
! See also: [[CSVFile_:obj_GetHeader2]], [[CSVFile_:obj_setHeaderIndx]]

INTERFACE
  MODULE SUBROUTINE obj_GetHeader1(obj, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! Names of the header row, one per column
  END SUBROUTINE obj_GetHeader1
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetHeader@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Returns the name of one column of the header row.
!
! `Read` stores the row given by `SetHeaderIndx` as the header.
! This routine returns the name of column `icol`.
! If the file has no header, `val` is an empty string.
!
! @warning
! In release builds this routine does not check `icol`.
! It must lie within `Getncols()`.
! @endwarning
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/GetHeader_test_1.F90)
!
! See also: [[CSVFile_:obj_GetHeader1]], [[CSVFile_:obj_setHeaderIndx]]

INTERFACE
  MODULE SUBROUTINE obj_GetHeader2(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    TYPE(String), INTENT(INOUT) :: val
    !! Name of column `icol`
  END SUBROUTINE obj_GetHeader2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the data type of each column.
!
! The type of a column comes from its cell in the first data row.
! Each entry of `dataType` is one of these constants.
!
! - `csv_type_string`
! - `csv_type_real`
! - `csv_type_integer`
! - `csv_type_logical`
!
! If no data has been read, `dataType` stays unallocated.
! It also stays unallocated if the file has no data rows, for example
! a file with only a header.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/GetDataTypes_test_1.F90)
! - [test 2](|classes|CSVFile/examples/GetDataTypes_test_2.F90)
!   with a file that has only a header
!
! See also: [[CSVFile_:GetValue]]

INTERFACE
  MODULE PURE SUBROUTINE obj_getDataTypes(obj, dataType)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: dataType(:)
    !! Data type of each column, `SIZE(dataType) = Getncols()`
  END SUBROUTINE obj_getDataTypes
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns one cell, converted to the type of `val`.
!
! The cell is at row `irow` and column `icol`.
! The type of `val` decides the conversion.
! These types are supported.
!
! - integers of kind `INT8`, `INT16`, `INT32` and `INT64`
! - reals of kind `REAL32` and `REAL64`
! - `LOGICAL(LGT)`
! - `CHARACTER(LEN=*)`
! - `String`
!
! An empty cell gives an empty character string.
! If no data has been read, `val` is not changed.
! For any other type of `val`, nothing is set.
!
! @warning
! This routine does not check `irow` and `icol`.
! Both must lie within `Getnrows()` and `Getncols()`.
! @endwarning
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/GetValue_test_1.F90)
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getValue(obj, irow, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: irow
    !! Row number, `1 <= irow <= Getnrows()`
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    CLASS(*), INTENT(OUT) :: val
    !! The converted value
  END SUBROUTINE obj_getValue
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns one column, converted to the type of `val`.
!
! This routine calls `GetValue` for each row of column `icol`.
! It supports the same types as `GetValue`.
! If `icol` is outside `1:Getncols()`, `val` is not changed.
!
! @note
! `val` must already have at least `Getnrows()` entries.
! The typed `Get` methods allocate `val` for you.
! @endnote
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the typed `Get` methods
!
! See also: [[CSVFile_:GetValue]]

INTERFACE
  MODULE SUBROUTINE obj_getColumn(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    CLASS(*), INTENT(INOUT) :: val(:)
    !! The converted column, `SIZE(val) >= Getnrows()`
  END SUBROUTINE obj_getColumn
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as a `REAL(REAL32)` array.
!
! Returns column `icol` of the file as a `REAL(REAL32)` array.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_GetRealColumn_real32(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getRealColumn_real32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as a `REAL(REAL64)` array.
!
! Returns column `icol` of the file as a `REAL(REAL64)` array.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_GetRealColumn_real64(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getRealColumn_real64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as a `RealVector_`.
!
! Returns column `icol` of the file as a `RealVector_`.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getRealVectorColumn(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    TYPE(RealVector_), INTENT(INOUT) :: val
    !! The column, stored in `val%val` with size `Getnrows()`
  END SUBROUTINE obj_getRealVectorColumn
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as an `INTEGER(INT8)` array.
!
! Returns column `icol` of the file as an `INTEGER(INT8)` array.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getIntColumn_int8(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getIntColumn_int8
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as an `INTEGER(INT16)` array.
!
! Returns column `icol` of the file as an `INTEGER(INT16)` array.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getIntColumn_int16(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getIntColumn_int16
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as an `INTEGER(INT32)` array.
!
! Returns column `icol` of the file as an `INTEGER(INT32)` array.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getIntColumn_int32(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getIntColumn_int32
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as an `INTEGER(INT64)` array.
!
! Returns column `icol` of the file as an `INTEGER(INT64)` array.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getIntColumn_int64(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getIntColumn_int64
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as an `IntVector_`.
!
! Returns column `icol` of the file as an `IntVector_`.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getIntVectorColumn(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    TYPE(IntVector_), INTENT(INOUT) :: val
    !! The column, stored in `val%val` with size `Getnrows()`
  END SUBROUTINE obj_getIntVectorColumn
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as an array of `String`.
!
! Returns column `icol` of the file as an array of `String`.
! It allocates `val` with `Getnrows()` entries and copies each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getStringColumn(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getStringColumn
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a column as a `LOGICAL(LGT)` array.
!
! Returns column `icol` of the file as a `LOGICAL(LGT)` array.
! It allocates `val` with `Getnrows()` entries and converts each cell.
! If the file holds no data, `val` has size 0.
! If `icol` is outside `1:Getncols()`, the entries are not set.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Get_test_1.F90)
!   through the generic `Get`
!
! See also: [[CSVFile_:GetColumn]]

INTERFACE
  MODULE SUBROUTINE obj_getLogicalColumn(obj, icol, val)
    CLASS(CSVFile_), INTENT(IN) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: icol
    !! Column number, `1 <= icol <= Getncols()`
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! The column, `SIZE(val) = Getnrows()`
  END SUBROUTINE obj_getLogicalColumn
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the options of the CSV file object.
!
! If `chunk_size` is absent, it is reset to its default.
! The echo options change when you pass them and stay unchanged otherwise.
!
! Changes:
!
! - 2026-12-14: removed the unused arguments `isQuotedStrings`,
!   `isQuotedData`, `TrueChar` and `FalseChar`
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/SetCSVFileProperties_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_setCSVFileProperties(obj, chunk_size, echostat, &
                                             echounit)
    CLASS(CSVFile_), INTENT(INOUT) :: obj
    !! CSV file object
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: chunk_size
    !! number of entries added each time a vector grows,
    !! default `MAX_CHUNK_SIZE`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: echostat
    !! switch echo of the file operations on or off
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: echounit
    !! unit number that receives the echo
  END SUBROUTINE obj_setCSVFileProperties
END INTERFACE

!----------------------------------------------------------------------------
!                                                   setSkipRows@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the rows that the reader skips.
!
! The routine stores `indx` and removes duplicate row numbers.
! It replaces any earlier list of skipped rows.
! Call this routine before reading the file.
! A row number that names a comment, a blank line, the header or a
! line past the end of the file has no effect.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/SetSkipRows_test_1.F90)
! - [test 2](|classes|CSVFile/examples/SetSkipRows_test_2.F90)
!   with rows that are not data rows, and another comment symbol
!
! See also: [[CSVFile_:obj_CSVFileRead]]

INTERFACE
  MODULE SUBROUTINE obj_setSkipRows(obj, indx)
    CLASS(CSVFile_), INTENT(INOUT) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! row numbers to skip
  END SUBROUTINE obj_setSkipRows
END INTERFACE

!----------------------------------------------------------------------------
!                                                  setHeaderIndx@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the row number of the header row.
!
! The default is 0, which means the file has no header.
! Call this routine before reading the file.
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/SetHeaderIndx_test_1.F90)
!
! See also: [[CSVFile_:obj_CSVFileRead]]

INTERFACE
  MODULE SUBROUTINE obj_setHeaderIndx(obj, indx)
    CLASS(CSVFile_), INTENT(INOUT) :: obj
    !! CSV file object
    INTEGER(I4B), INTENT(IN) :: indx
    !! row number of the header, 0 means no header
  END SUBROUTINE obj_setHeaderIndx
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Read@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-11
! summary: Reads the whole CSV file into memory.
!
! The routine stores every cell as a string in `obj`.
! It skips comment lines, blank lines and the rows set by `SetSkipRows`.
! It stores the row given by `SetHeaderIndx` as the header.
! The header row is read even if `SetSkipRows` names it.
! The first stored row sets the number of columns.
!
! A first pass counts the data rows with the same tests as the read.
! So `Getnrows` is always the number of stored rows.
! Skipped row numbers that name a comment, a blank line, the header or
! a line past the end of the file do not change it.
!
! Two separators in a row give an empty cell, so `1,,3` has three cells.
! The empty cell is stored as an empty string in its own column.
! A row with fewer cells gets empty cells at its end.
! A row with more cells loses the extra cells.
! A blank separator is an exception: a run of blanks is one separator.
!
! Changes:
!
! - 2026-12-14: empty cells keep their column, blank lines are skipped
! - 2026-12-14: nrows counts the stored rows; the header is never skipped
!
! If the file is not open, or is at its end, the routine raises an error
! and returns.
!
! @note
! Row numbers for `SetSkipRows` and `SetHeaderIndx` count every record of
! the file, comment lines included.
! @endnote
!
! Examples
!
! - [test 1](|classes|CSVFile/examples/Read_test_1.F90)
! - [test 2](|classes|CSVFile/examples/Read_test_2.F90)
!   with an empty cell and blank lines
!
! See also: [[CSVFile_:obj_setSkipRows]], [[CSVFile_:obj_setHeaderIndx]]

INTERFACE
  MODULE SUBROUTINE obj_CSVFileRead(obj, iostat)
    CLASS(CSVFile_), INTENT(INOUT) :: obj
    !! CSV file object, it must be open
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: iostat
    !! I/O status code of the last read
  END SUBROUTINE obj_CSVFileRead
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDataType@Auxilary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the data type of the text stored in a string.
!
! This elemental function inspects `astr` and tests the types in this
! order.
!
! 1. integer
! 2. real
! 3. logical
!
! It returns the code of the first type that matches.
! If none matches, the text is a string.
!
! Returns:
!   dataType : INTEGER(I4B) - one of `csv_type_integer`, `csv_type_real`,
!   `csv_type_logical` or `csv_type_string`
!
! See also: [[CSVFile_:GetDataTypes]]

INTERFACE
  MODULE ELEMENTAL FUNCTION GetDataType(astr) RESULT(dataType)
    TYPE(String), INTENT(IN) :: astr
    !! text to inspect
    INTEGER(I4B) :: dataType
    !! data type code of `astr`
  END FUNCTION GetDataType
END INTERFACE

END MODULE CSVFile_Class
