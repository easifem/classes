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
! date: 2026-02-12
! summary: module for working with toml files
!
! This module provides utilities for working with TOML files.
! It uses the `tomlf` package.
! This module provides the following routines.
!
! - `GetValue` reads values from a toml table. It allocates the output.
! - `GetValue_` reads values from a toml table into an array that the
!   caller allocates.
! - `TomlArrayLength` returns the number of entries of a toml array.

MODULE TomlUtility
USE tomlf, ONLY: toml_table
USE GlobalData, ONLY: I4B, INT8, INT16, INT32, INT64, REAL32, REAL64, &
                      stdout, stderr, CHAR_LF, LGT
USE TxtFile_Class, ONLY: TxtFile_
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String

IMPLICIT NONE

PRIVATE

CHARACTER(*), PARAMETER :: modName = "TomlUtility"

PUBLIC :: GetValue
PUBLIC :: GetValue_
PUBLIC :: TomlArrayLength

!----------------------------------------------------------------------------
!                                                      GetValue@BasicMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Parses an open toml file into a toml table
!
! This routine parses the file `afile` and returns its content in
! `table`. It is a private helper. Call [[GetValue_from_file_master]]
! through the generic name `GetValue` instead.
!
! @note
! `afile` must be open with read access.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)
!
! See also: [[GetValue_from_filename]], [[GetValue_from_file_master]]

INTERFACE
  MODULE SUBROUTINE GetValue_from_file(table, afile)
    TYPE(toml_table), ALLOCATABLE, INTENT(INOUT) :: table
    !! the toml table that receives the parsed content
    TYPE(TxtFile_), INTENT(INOUT) :: afile
    !! an open text file with read access
  END SUBROUTINE GetValue_from_file
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetValue@BasicMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Reads a toml file by name into a toml table
!
! This routine opens the file `filename`, parses it and returns its
! content in `table`. It is a private helper. Call
! [[GetValue_from_file_master]] through the generic name `GetValue`
! instead.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)
!
! See also: [[GetValue_from_file]], [[GetValue_from_file_master]]

INTERFACE
  MODULE SUBROUTINE GetValue_from_filename(table, filename)
    TYPE(toml_table), ALLOCATABLE, INTENT(INOUT) :: table
    !! the toml table that receives the parsed content
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the toml file
  END SUBROUTINE GetValue_from_filename
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetValue@BasicMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Loads a toml file into a toml table
!
! This routine parses a toml file and returns its content in `table`.
! Pass the file either as an open `afile` or by its `filename`.
!
! If both are present, the routine parses the file twice. The second
! parse, from `filename`, replaces the first.
!
! @note
! Pass at least one of `afile` and `filename`. In debug builds, the
! routine raises an error when both are missing.
! @endnote
!
! @note
! `afile` must be open with read access.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)
!
! See also: [[GetValue_from_file]], [[GetValue_from_filename]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_from_file_master(table, afile, filename)
    TYPE(toml_table), ALLOCATABLE, INTENT(INOUT) :: table
    !! the toml table that receives the parsed content
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! an open text file with read access
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
  END SUBROUTINE GetValue_from_file_master
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                      GetValue@BasicMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Returns the number of entries of a toml array
!
! This function looks up `key` in `table` and returns the length of the
! array stored there. It returns 0 if the key is missing or is not an
! array.
!
! Returns:
!   ans : INTEGER(I4B) - length of the array, or 0
!
! Examples
!
! - [test 1](|classes|Toml/examples/TomlArrayLength_test_1.F90)

INTERFACE TomlArrayLength
  MODULE FUNCTION ArrayLength(table, key, origin, stat) RESULT(ans)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to search
    CHARACTER(*), INTENT(IN) :: key
    !! key of the array in `table`
    INTEGER(I4B) :: ans
    !! length of the array, 0 if `key` is not an array
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the lookup, a `toml_stat` value
  END FUNCTION ArrayLength
END INTERFACE TomlArrayLength

!----------------------------------------------------------------------------
!                                                 GetValue@Int8ScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-17
! summary: Reads a scalar `INTEGER(INT8)` from a toml table
!
! This routine reads the value stored under `key` in `table`.
!
! If the key is missing, or its value is not an integer that fits in
! `INTEGER(INT8)`, the routine sets `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int8( &
    table, key, VALUE, default_value, origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT8), INTENT(INOUT) :: VALUE
    !! the value read, or `default_value` if the read fails
    INTEGER(INT8), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int8
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                  GetValue@Int8VectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a vector of `INTEGER(INT8)` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Int8_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int8_r1(table, key, VALUE, origin, stat, &
                                     isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int8_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                            GetValue@Int8StaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `INTEGER(INT8)` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `tsize` to the number of entries it read. If no source
! works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Int8_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int8_r1_static(table, key, VALUE, tsize, &
                                            origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT8), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int8_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                  GetValue@Int8MatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `INTEGER(INT8)` from a toml table
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives a 0 x 0 matrix.
! @endnote
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! See also: [[GetValue_Int8_r2_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int8_r2(table, key, VALUE, origin, stat, &
                                     isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int8_r2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                           GetValue_@Int8StaticMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a matrix of `INTEGER(INT8)` into an existing array
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It does not allocate `VALUE`. The data fills `VALUE(1:nrow, 1:ncol)`.
!
! @note
! `VALUE` must be large enough for the data. Allocate it before the call.
! Debug builds stop with an error if the data does not fit.
! @endnote
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false. Then `nrow`
! and `ncol` are zero.
!
! All rows of a toml array must have the same length. An empty array,
! `key = []`, is found and gives `nrow = ncol = 0`.
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! See also: [[GetValue_Int8_r2]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int8_r2_static( &
    table, key, VALUE, origin, stat, isFound, nrow, ncol)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT8), INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read, in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int8_r2_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                 GetValue@Int16ScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-17
! summary: Reads a scalar `INTEGER(INT16)` from a toml table
!
! This routine reads the value stored under `key` in `table`.
!
! If the key is missing, or its value is not an integer that fits in
! `INTEGER(INT16)`, the routine sets `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int16(table, key, VALUE, default_value, &
                                   origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT16), INTENT(INOUT) :: VALUE
    !! the value read, or `default_value` if the read fails
    INTEGER(INT16), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int16
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                GetValue@Int16VectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a vector of `INTEGER(INT16)` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Int16_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int16_r1(table, key, VALUE, origin, stat, &
                                      isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int16_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                          GetValue@Int16StaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `INTEGER(INT16)` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `tsize` to the number of entries it read. If no source
! works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Int16_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int16_r1_static( &
    table, key, VALUE, tsize, origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT16), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int16_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                GetValue@Int16MatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `INTEGER(INT16)` from a toml table
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives a 0 x 0 matrix.
! @endnote
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! Examples
!
! - [test 6](|classes|Toml/examples/GetValue_test_6.F90)
!   a missing key leaves `VALUE` unchanged
!
! See also: [[GetValue_Int16_r2_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int16_r2(table, key, VALUE, origin, stat, &
                                      isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int16_r2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                          GetValue@Int16StaticMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `INTEGER(INT16)` into an existing array
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It does not allocate `VALUE`. The data fills `VALUE(1:nrow, 1:ncol)`.
!
! @note
! `VALUE` must be large enough for the data. Allocate it before the call.
! Debug builds stop with an error if the data does not fit.
! @endnote
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false. Then `nrow`
! and `ncol` are zero.
!
! All rows of a toml array must have the same length. An empty array,
! `key = []`, is found and gives `nrow = ncol = 0`.
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! See also: [[GetValue_Int16_r2]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int16_r2_static(table, key, VALUE, origin, &
                                             stat, isFound, nrow, ncol)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT16), INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read, in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int16_r2_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                 GetValue@Int32ScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-17
! summary: Reads a scalar `INTEGER(INT32)` from a toml table
!
! This routine reads the value stored under `key` in `table`.
!
! If the key is missing, or its value is not an integer that fits in
! `INTEGER(INT32)`, the routine sets `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int32(table, key, VALUE, default_value, &
                                   origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT32), INTENT(INOUT) :: VALUE
    !! the value read, or `default_value` if the read fails
    INTEGER(INT32), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int32
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                GetValue@Int32VectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a vector of `INTEGER(INT32)` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! Examples
!
! - [test 2](|classes|Toml/examples/GetValue_test_2.F90)
!
! See also: [[GetValue_Int32_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int32_r1(table, key, VALUE, origin, stat, &
                                      isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int32_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                           GetValue@Int32StaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `INTEGER(INT32)` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `tsize` to the number of entries it read. If no source
! works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue__test_1.F90)
! - [test 4](|classes|Toml/examples/GetValue__test_4.F90)
!   reads text files
! - [test 6](|classes|Toml/examples/GetValue__test_6.F90)
!   reads a text file with several values per line
!
! See also: [[GetValue_Int32_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int32_r1_static(table, key, VALUE, tsize, &
                                             origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT32), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int32_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                GetValue@Int32MatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `INTEGER(INT32)` from a toml table
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives a 0 x 0 matrix.
! @endnote
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! Examples
!
! - [test 3](|classes|Toml/examples/GetValue_test_3.F90)
!   reads all sources and a missing key
! - [test 5](|classes|Toml/examples/GetValue_test_5.F90)
!   reads a csv version 1 file with three columns
! - [test 7](|classes|Toml/examples/GetValue_test_7.F90)
!   reads an empty toml array
!
! See also: [[GetValue_Int32_r2_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int32_r2(table, key, VALUE, origin, stat, &
                                      isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int32_r2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                GetValue_@Int32StaticMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `INTEGER(INT32)` into an existing array
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It does not allocate `VALUE`. The data fills `VALUE(1:nrow, 1:ncol)`.
!
! @note
! `VALUE` must be large enough for the data. Allocate it before the call.
! Debug builds stop with an error if the data does not fit.
! @endnote
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false. Then `nrow`
! and `ncol` are zero.
!
! All rows of a toml array must have the same length. An empty array,
! `key = []`, is found and gives `nrow = ncol = 0`.
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! Examples
!
! - [test 2](|classes|Toml/examples/GetValue__test_2.F90)
!   reads toml arrays, a scalar, csv files and a missing key
! - [test 4](|classes|Toml/examples/GetValue__test_4.F90)
!   reads a text file
! - [test 5](|classes|Toml/examples/GetValue__test_5.F90)
!   reads a csv version 1 file with three columns
! - [test 7](|classes|Toml/examples/GetValue_test_7.F90)
!   reads an empty toml array
!
! See also: [[GetValue_Int32_r2]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int32_r2_static(table, key, VALUE, origin, &
                                             stat, isFound, nrow, ncol)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT32), INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read, in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int32_r2_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                GetValue@Int64ScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-17
! summary: Reads a scalar `INTEGER(INT64)` from a toml table
!
! This routine reads the value stored under `key` in `table`.
!
! If the key is missing, or its value is not an integer that fits in
! `INTEGER(INT64)`, the routine sets `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int64(table, key, VALUE, default_value, &
                                   origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT64), INTENT(INOUT) :: VALUE
    !! the value read, or `default_value` if the read fails
    INTEGER(INT64), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int64
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                GetValue@Int64VectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a vector of `INTEGER(INT64)` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Int64_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int64_r1(table, key, VALUE, origin, stat, &
                                      isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int64_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                         GetValue_@Int64StaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `INTEGER(INT64)` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1, 2, 3]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `tsize` to the number of entries it read. If no source
! works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Int64_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int64_r1_static(table, key, VALUE, tsize, &
                                             origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT64), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Int64_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                 GetValue@Int64MatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `INTEGER(INT64)` from a toml table
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives a 0 x 0 matrix.
! @endnote
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! See also: [[GetValue_Int64_r2_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Int64_r2(table, key, VALUE, origin, stat, &
                                      isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int64_r2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                         GetValue_@Int64StaticMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a matrix of `INTEGER(INT64)` into an existing array
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It does not allocate `VALUE`. The data fills `VALUE(1:nrow, 1:ncol)`.
!
! @note
! `VALUE` must be large enough for the data. Allocate it before the call.
! Debug builds stop with an error if the data does not fit.
! @endnote
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1, 2], [3, 4]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false. Then `nrow`
! and `ncol` are zero.
!
! All rows of a toml array must have the same length. An empty array,
! `key = []`, is found and gives `nrow = ncol = 0`.
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! See also: [[GetValue_Int64_r2]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Int64_r2_static(table, key, VALUE, origin, &
                                             stat, isFound, nrow, ncol)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    INTEGER(INT64), INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read, in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Int64_r2_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                               GetValue@Real32ScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-17
! summary: Reads a scalar `REAL(REAL32)` from a toml table
!
! This routine reads the value stored under `key` in `table`.
! The routine also reads a toml integer and converts it to real.
!
! If the key is missing or its value is not a number, the routine sets
! `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Real32(table, key, VALUE, default_value, &
                                    origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL32), INTENT(INOUT) :: VALUE
    !! the value read, or `default_value` if the read fails
    REAL(REAL32), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Real32
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                               GetValue@Real32VectorMehtods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a vector of `REAL(REAL32)` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1.5, 2.5]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Real32_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Real32_r1(table, key, VALUE, origin, stat, &
                                       isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Real32_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                         GetValue@Real32StaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `REAL(REAL32)` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1.5, 2.5]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `tsize` to the number of entries it read. If no source
! works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! See also: [[GetValue_Real32_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Real32_r1_static( &
    table, key, VALUE, tsize, origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL32), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Real32_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                GetValue@Real32MatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `REAL(REAL32)` from a toml table
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1.0, 2.0], [3.0, 4.0]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives a 0 x 0 matrix.
! @endnote
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! See also: [[GetValue_Real32_r2_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Real32_r2(table, key, VALUE, origin, stat, &
                                       isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Real32_r2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                         GetValue_@Real32StaticMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `REAL(REAL32)` into an existing array
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It does not allocate `VALUE`. The data fills `VALUE(1:nrow, 1:ncol)`.
!
! @note
! `VALUE` must be large enough for the data. Allocate it before the call.
! Debug builds stop with an error if the data does not fit.
! @endnote
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1.0, 2.0], [3.0, 4.0]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false. Then `nrow`
! and `ncol` are zero.
!
! All rows of a toml array must have the same length. An empty array,
! `key = []`, is found and gives `nrow = ncol = 0`.
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! See also: [[GetValue_Real32_r2]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Real32_r2_static(table, key, VALUE, origin, &
                                              stat, isFound, nrow, ncol)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL32), INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read, in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Real32_r2_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                               GetValue@Real64ScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-17
! summary: Reads a scalar `REAL(REAL64)` from a toml table
!
! This routine reads the value stored under `key` in `table`.
! The routine also reads a toml integer and converts it to real.
!
! If the key is missing or its value is not a number, the routine sets
! `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Real64(table, key, VALUE, default_value, &
                                    origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL64), INTENT(INOUT) :: VALUE
    !! the value read, or `default_value` if the read fails
    REAL(REAL64), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Real64
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                               GetValue@Real64VectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a vector of `REAL(REAL64)` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1.5, 2.5]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! Examples
!
! - [test 2](|classes|Toml/examples/GetValue_test_2.F90)
!
! See also: [[GetValue_Real64_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Real64_r1(table, key, VALUE, origin, stat, &
                                       isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Real64_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                         GetValue@Real64StaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `REAL(REAL64)` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [1.5, 2.5]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `tsize` to the number of entries it read. If no source
! works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue__test_1.F90)
! - [test 4](|classes|Toml/examples/GetValue__test_4.F90)
!   reads text files
!
! See also: [[GetValue_Real64_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Real64_r1_static( &
    table, key, VALUE, tsize, origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL64), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Real64_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                GetValue@Real64MatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `REAL(REAL64)` from a toml table
!
! This routine reads a matrix from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1.0, 2.0], [3.0, 4.0]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives a 0 x 0 matrix.
! @endnote
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! Examples
!
! - [test 3](|classes|Toml/examples/GetValue_test_3.F90)
!   reads a toml array and a missing key
!
! See also: [[GetValue_Real64_r2_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Real64_r2(table, key, VALUE, origin, stat, &
                                       isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Real64_r2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                        GetValue_@Real64StaticMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a matrix of `REAL(REAL64)` into an existing array
!
! This routine reads a matrix from `table` and stores it in the leading
! block of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [[1.0, 2.0], [3.0, 4.0]]`. Each inner array is one row.
! 2. A single value under `key`. The matrix then has one row and one
!    column.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `nrow` and `ncol` to the shape it read. If no source
! works, it sets both to 0 and `isFound` to false.
!
! @warning
! Release builds do not check the size of `VALUE`. A matrix larger than
! `VALUE` writes outside the array.
! @endwarning
!
! In a text file, lines that start with `#` are comments. The remaining
! lines are the rows of the matrix.
!
! A csv file starts with three header lines. They give the version,
! `nrow` and `ncol`. The version sets the layout of the data lines.
!
! 1. Version 1: each csv column is one column of `VALUE`.
! 2. Version 2: each line holds `row, col, value`. It sets
!    `VALUE(row, col)`.
! 3. Version 3: each line holds `r1, r2, c1, c2, value`. It sets
!    `VALUE(r1:r2, c1:c2)`.
!
! Examples
!
! - [test 2](|classes|Toml/examples/GetValue__test_2.F90)
!   reads toml arrays, a scalar, csv files and a missing key
!
! See also: [[GetValue_Real64_r2]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Real64_r2_static(table, key, VALUE, origin, &
                                              stat, isFound, nrow, ncol)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    REAL(REAL64), INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read, stored in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Real64_r2_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                               GetValue@StringScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-08-02
! summary: Reads a scalar `String` from a toml table
!
! This routine reads the value stored under `key` in `table`.
!
! If the key is missing, or its value is not a string, the routine sets
! `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_String( &
    table, key, VALUE, default_value, origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    TYPE(String), INTENT(INOUT) :: VALUE
    !! the string read, or `default_value` if the read fails
    CHARACTER(*), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_String
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                               GetValue@StringVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a vector of `String` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries two sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = ["a", "b"]`.
! 2. A single string under `key`. The vector then has one entry.
!
! If neither source works, the routine sets `isFound` to false.
!
! @note
! Unlike the numeric versions, this routine cannot read a file.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_4.F90)
!
! See also: [[GetValue_String_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_String_r1(table, key, VALUE, origin, stat, &
                                       isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_String_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                          GetValue@StringStaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `String` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries two sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = ["a", "b"]`.
! 2. A single string under `key`. The vector then has one entry.
!
! The routine sets `tsize` to the number of entries it read. If neither
! source works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! Unlike the numeric versions, this routine cannot read a file.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue__test_3.F90)
!
! See also: [[GetValue_String_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_String_r1_static( &
    table, key, VALUE, tsize, origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    TYPE(String), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_String_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                GetValue@StringMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-15
! summary: Reads a matrix of `String` from a toml table
!
! This routine reads a matrix of strings from `table` and stores it in
! `VALUE`. It allocates `VALUE` to the size of the data.
!
! The routine tries two sources in this order. It stops at the first one
! that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [["a", "b"], ["c", "d"]]`. Each inner array is one row.
! 2. A single string under `key`. The matrix then has one row and one
!    column.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives a 0 x 0 matrix.
! @endnote
!
! Examples
!
! - [test 4](|classes|Toml/examples/GetValue_test_4.F90)
!   reads a toml array and a single string
! - [test 7](|classes|Toml/examples/GetValue_test_7.F90)
!   reads an empty toml array
!
! See also: [[GetValue_String_r2_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_String_r2(table, key, VALUE, origin, stat, &
                                       isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_String_r2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                        GetValue_@StringStaticMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a matrix of `String` into an existing array
!
! This routine reads a matrix of strings from `table` and stores it in
! the leading block of `VALUE`. It does not allocate `VALUE`. The caller
! passes an array that is large enough.
!
! The routine tries two sources in this order. It stops at the first one
! that works.
!
! 1. A toml array of arrays under `key`, for example
!    `key = [["a", "b"], ["c", "d"]]`. Each inner array is one row.
! 2. A single string under `key`. The matrix then has one row and one
!    column.
!
! The routine sets `nrow` and `ncol` to the shape it read. If no source
! works, it sets both to 0 and `isFound` to false.
!
! @warning
! Release builds do not check the size of `VALUE`. A matrix larger than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! All rows of a toml array must have the same length.
! An empty array, `key = []`, is found and gives `nrow = ncol = 0`.
! @endnote
!
! Examples
!
! - [test 3](|classes|Toml/examples/GetValue__test_3.F90)
!   reads a toml array of rows, a single string and a missing key
! - [test 7](|classes|Toml/examples/GetValue_test_7.F90)
!   reads an empty toml array
!
! See also: [[GetValue_String_r2]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_String_r2_static(table, key, VALUE, origin, &
                                              stat, isFound, nrow, ncol)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    TYPE(String), INTENT(INOUT) :: VALUE(:, :)
    !! the matrix read, stored in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_String_r2_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                 GetValue@BoolScalarMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Reads a scalar `LOGICAL(LGT)` from a toml table
!
! This routine reads the value stored under `key` in `table`.
!
! If the key is missing, or its value is not a toml boolean, the routine
! sets `VALUE` to `default_value`.
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_1.F90)

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Bool( &
    table, key, VALUE, default_value, origin, stat, isFound)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    LOGICAL(LGT), INTENT(INOUT) :: VALUE
    !! the value read, or `default_value` if the read fails
    LOGICAL(LGT), INTENT(IN) :: default_value
    !! value used when the read fails
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
  END SUBROUTINE GetValue_Bool
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                 GetValue@BoolVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-29
! summary: Reads a vector of `LOGICAL(LGT)` from a toml table
!
! This routine reads a vector from `table` and stores it in `VALUE`.
! It allocates `VALUE` to the size of the data.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [true, false]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! If no source works, the routine sets `isFound` to false.
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue_test_4.F90)
!
! See also: [[GetValue_Bool_r1_static]]

INTERFACE GetValue
  MODULE SUBROUTINE GetValue_Bool_r1(table, key, VALUE, origin, stat, &
                                     isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! the vector read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Bool_r1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                            GetValue@BoolStaticVectorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary: Reads a vector of `LOGICAL(LGT)` into an existing array
!
! This routine reads a vector from `table` and stores it in the first
! entries of `VALUE`. It does not allocate `VALUE`. The caller passes an
! array that is large enough. Debug builds stop with an error if the
! data does not fit.
!
! The routine tries three sources in this order. It stops at the first
! one that works.
!
! 1. A toml array under `key`, for example `key = [true, false]`.
! 2. A single value under `key`. The vector then has one entry.
! 3. A string under `key` that names a file. The routine parses a `.csv`
!    file as csv data. It parses any other file as a text file.
!
! The routine sets `tsize` to the number of entries it read. If no source
! works, it sets `tsize` to 0 and `isFound` to false.
!
! @warning
! The routine does not check the size of `VALUE`. A vector longer than
! `VALUE` writes outside the array.
! @endwarning
!
! @note
! In a text file, lines that start with `#` are comments. A csv file must
! start with three header lines giving the version, `nrow` and `ncol`.
! @endnote
!
! Examples
!
! - [test 1](|classes|Toml/examples/GetValue__test_3.F90)
!
! See also: [[GetValue_Bool_r1]]

INTERFACE GetValue_
  MODULE SUBROUTINE GetValue_Bool_r1_static(table, key, VALUE, tsize, &
                                            origin, stat, isFound, isScalar)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table to read from
    CHARACTER(*), INTENT(IN) :: key
    !! key of the value in `table`
    LOGICAL(LGT), INTENT(INOUT) :: VALUE(:)
    !! the vector read, stored in `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries read
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
    !! position of the value in the toml source
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
    !! status of the read, a `toml_stat` value
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
    !! true if the read succeeded
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isScalar
    !! true if the data came from a single value
  END SUBROUTINE GetValue_Bool_r1_static
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2025-05-29
! summary:  GetValue Integer Vectors

! INTERFACE
!   MODULE SUBROUTINE GetValue_Bool_r2(table, key, VALUE, origin, stat, &
!                                      isFound)
!     TYPE(toml_table), INTENT(INOUT) :: table
!     CHARACTER(*), INTENT(IN) :: key
!     LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
!     INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
!     INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
!     LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
!   END SUBROUTINE GetValue_Bool_r2
! END INTERFACE

! INTERFACE GetValue
!   MODULE PROCEDURE GetValue_Bool_r2
! END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                           GetValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-15
! summary:  Get the value of vector of Bool without allocation

! INTERFACE
!   MODULE SUBROUTINE GetValue_Bool_r2_static(table, key, VALUE, nrow, ncol, &
!                                             origin, stat, isFound)
!     TYPE(toml_table), INTENT(INOUT) :: table
!     CHARACTER(*), INTENT(IN) :: key
!     LOGICAL(LGT), INTENT(INOUT) :: VALUE(:, :)
!     INTEGER(I4B), INTENT(OUT) :: nrow, ncol
!     INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
!     INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
!     LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isFound
!   END SUBROUTINE GetValue_Bool_r2_static
! END INTERFACE

! INTERFACE GetValue_
!   MODULE PROCEDURE GetValue_Bool_r2_static
! END INTERFACE GetValue_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TomlUtility
