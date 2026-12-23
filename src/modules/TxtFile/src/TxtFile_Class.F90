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
! date: 2 May 2021
! summary: module for I/O defines the derived type for a Fortran File object.

MODULE TxtFile_Class
USE BaseType, ONLY: IntVector_
USE BaseType, ONLY: RealVector_
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE
INTEGER(I4B), PARAMETER :: maxStrLen = 256
PUBLIC :: TxtFilePointer_
PUBLIC :: TxtFile_
PUBLIC :: TypeTxtFile
PUBLIC :: TxtFileInitiate
PUBLIC :: TxtFileDeallocate
PUBLIC :: TxtFileWrite

!----------------------------------------------------------------------------
!                                                                 TxtFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Text file object that extends `FortranFile_`
!
! `TxtFile_` reads and writes plain text files.
! It extends `FortranFile_` and keeps that type's file handling.
! The file is always sequential and formatted.
!
! The type adds an optional echo.
! When echo is on, each line read from the file is also written to
! the echo unit.
!
! Use `Initiate` to set up the object and `Deallocate` to reset it.

TYPE, EXTENDS(FortranFile_) :: TxtFile_
  PRIVATE
  LOGICAL(LGT) :: echostat = .FALSE.
  !! If true, lines read from the file are also written to `echounit`.
  !! The default is false.
  INTEGER(I4B) :: echounit = -1
  !! Unit number that receives the echoed lines.
  !! The value -1 means there is no echo unit.

CONTAINS

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  FINAL :: obj_Final

  ! GET:
  ! @EnquireMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsValidRecord => obj_IsValidRecord

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetEchoStat => obj_SetEchoStat
  PROCEDURE, PUBLIC, PASS(obj) :: SetEchoUnit => obj_SetEchoUnit

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetEchoStat => obj_GetEchoStat
  PROCEDURE, PUBLIC, PASS(obj) :: GetEchoUnit => obj_GetEchoUnit
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalRecords => obj_GetTotalRecords
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalData => obj_GetTotalData
  !! Returns the total number of data values in the file.
  !! It adds up the values of all valid records.
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalDataBounds => obj_GetTotalDataBounds
  !! Returns the number of records and the most values in one record.
  !! Use these numbers to size a matrix before reading it.

  ! IO:
  ! @ReadMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ReadLine => obj_ReadLine
  !! Read the next line of the file into a string
  PROCEDURE, PUBLIC, PASS(obj) :: ReadLines => obj_ReadLines
  !! Read all valid records into an array of strings
  PROCEDURE, PRIVATE, PASS(obj) :: Read1 => obj_Read1
  !! Read a character value
  PROCEDURE, PRIVATE, PASS(obj) :: Read2 => obj_Read2
  !! Read a boolean scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Read3 => obj_Read3
  !! Read an 8-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Read4 => obj_Read4
  !! Read a 16-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Read5 => obj_Read5
  !! Read a 32-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Read6 => obj_Read6
  !! Read a 64-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Read7 => obj_Read7
  !! Read a 32-bit real scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Read8 => obj_Read8
  !! Read a 64-bit real scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Read9 => obj_Read9
  !! Read an 8-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Read10 => obj_Read10
  !! Read a 16-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Read11 => obj_Read11
  !! Read a 32-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Read12 => obj_Read12
  !! Read a 64-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Read13 => obj_Read13
  !! Read an `IntVector_` object
  PROCEDURE, PRIVATE, PASS(obj) :: Read14 => obj_Read14
  !! Read an array of `IntVector_` objects
  PROCEDURE, PRIVATE, PASS(obj) :: Read15 => obj_Read15
  !! Read a boolean vector
  PROCEDURE, PRIVATE, PASS(obj) :: Read16 => obj_Read16
  !! Read a 32-bit real vector
  PROCEDURE, PRIVATE, PASS(obj) :: Read17 => obj_Read17
  !! Read a 64-bit real vector
  PROCEDURE, PRIVATE, PASS(obj) :: Read18 => obj_Read18
  !! Read a `RealVector_` object
  PROCEDURE, PRIVATE, PASS(obj) :: Read19 => obj_Read19
  !! Read an array of `RealVector_` objects
  PROCEDURE, PRIVATE, PASS(obj) :: Read20 => obj_Read20
  !! Read an 8-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Read21 => obj_Read21
  !! Read a 16-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Read22 => obj_Read22
  !! Read a 32-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Read23 => obj_Read23
  !! Read a 64-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Read24 => obj_Read24
  !! Read a 32-bit real matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Read25 => obj_Read25
  !! Read a 64-bit real matrix
  GENERIC, PUBLIC :: READ => ReadLine, ReadLines, Read1, Read2, Read3, &
    Read4, Read5, Read6, Read7, Read8, Read9, Read10, Read11, Read12, &
    Read13, Read14, Read15, Read16, Read17, Read18, Read19, Read20, &
    Read21, Read22, Read23, Read24, Read25

  ! IO:
  ! @WriteMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ConvertMarkdownToSource => &
    obj_ConvertMarkdownToSource
  !! Copy the code blocks of a markdown file into a source file
  PROCEDURE, PUBLIC, PASS(obj) :: WriteBlank => obj_WriteBlank
  !! Write an empty line
  PROCEDURE, PUBLIC, PASS(obj) :: nextRow => obj_WriteBlank
  !! Another name for `WriteBlank`
  PROCEDURE, PUBLIC, PASS(obj) :: WriteLine => obj_WriteLine
  !! Write a string as one line
  PROCEDURE, PUBLIC, PASS(obj) :: WriteLines => obj_WriteLines
  !! Write an array of strings, one line for each element
  PROCEDURE, PRIVATE, PASS(obj) :: Write1 => obj_Write1
  !! Write a character value
  PROCEDURE, PRIVATE, PASS(obj) :: Write2 => obj_Write2
  !! Write an 8-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Write3 => obj_Write3
  !! Write a 16-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Write4 => obj_Write4
  !! Write a 32-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Write5 => obj_Write5
  !! Write a 64-bit integer scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Write6 => obj_Write6
  !! Write an 8-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Write7 => obj_Write7
  !! Write a 16-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Write8 => obj_Write8
  !! Write a 32-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Write9 => obj_Write9
  !! Write a 64-bit integer vector
  PROCEDURE, PRIVATE, PASS(obj) :: Write10 => obj_Write10
  !! Write an 8-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Write11 => obj_Write11
  !! Write a 16-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Write12 => obj_Write12
  !! Write a 32-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Write13 => obj_Write13
  !! Write a 64-bit integer matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Write14 => obj_Write14
  !! Write an `IntVector_` object
  PROCEDURE, PRIVATE, PASS(obj) :: Write15 => obj_Write15
  !! Write an array of `IntVector_` objects
  PROCEDURE, PRIVATE, PASS(obj) :: Write16 => obj_Write16
  !! Write a 32-bit real scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Write17 => obj_Write17
  !! Write a 64-bit real scalar
  PROCEDURE, PRIVATE, PASS(obj) :: Write18 => obj_Write18
  !! Write a 32-bit real vector
  PROCEDURE, PRIVATE, PASS(obj) :: Write19 => obj_Write19
  !! Write a 64-bit real vector
  PROCEDURE, PRIVATE, PASS(obj) :: Write20 => obj_Write20
  !! Write a `RealVector_` object
  PROCEDURE, PRIVATE, PASS(obj) :: Write21 => obj_Write21
  !! Write an array of `RealVector_` objects
  PROCEDURE, PRIVATE, PASS(obj) :: Write22 => obj_Write22
  !! Write a 32-bit real matrix
  PROCEDURE, PRIVATE, PASS(obj) :: Write23 => obj_Write23
  !! Write a 64-bit real matrix
  GENERIC, PUBLIC :: WRITE => WriteBlank, WriteLine, WriteLines, Write1, &
    Write2, Write3, Write4, Write5, Write6, Write7, Write8, Write9, &
    Write10, Write11, Write12, Write13, Write14, Write15, Write16, &
    Write17, Write18, Write19, Write20, Write21, Write22, Write23
END TYPE TxtFile_

TYPE(TxtFile_), PARAMETER :: TypeTxtFile = TxtFile_()

!----------------------------------------------------------------------------
!                                                             TxtFilePointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a `TxtFile_` object
!
! Use it to build arrays of pointers to text files.

TYPE :: TxtFilePointer_
  CLASS(TxtFile_), POINTER :: ptr => NULL()
  !! Pointer to the text file. It is null by default.
END TYPE TxtFilePointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Initiates a text file object
!
! This routine sets the file name, the unit and the open options.
! It does not open the file.
!
! The file is always `"SEQUENTIAL"` and `"FORMATTED"`.
! The routine ignores the arguments `access`, `form`, `pad`, `position`
! and `recl`. They stay in the interface for compatibility.
!
! The write routines use `separator`. The read routines use `comment`
! and `separator` as default values of their own arguments.
!
! Changes:
!
! - 2026-12-15: the read routines use `comment` and `separator`
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Initiate_test_1.F90)
! - [test 2](|classes|TxtFile/examples/Initiate_test_2.F90)
!   with a separator and a comment symbol
!
! See also: [[obj_Deallocate]]

INTERFACE TxtFileInitiate
  MODULE SUBROUTINE obj_Initiate(obj, filename, unit, status, access, FORM, &
    & position, action, pad, recl, comment, separator, delimiter)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the file, with its path
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
    !! User specified unit number, it should  not be `stdout, stdin, stderr`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: status
    !! OLD, NEW, SCRATCH, REPLACE, UNKNOWN
    !! Default is REPLACE
    CHARACTER(*), OPTIONAL, INTENT(IN) :: access
    !! ignored, the file is always SEQUENTIAL
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! ignored, the file is always FORMATTED
    CHARACTER(*), OPTIONAL, INTENT(IN) :: position
    !! ignored
    CHARACTER(*), OPTIONAL, INTENT(IN) :: action
    !! READ, WRITE, READWRITE
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pad
    !! ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: recl
    !! ignored
    CHARACTER(*), OPTIONAL, INTENT(IN) :: comment
    !! comment symbol of the file. Default is `"#"`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: separator
    !! separator between data items, one character. Default is a space.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: delimiter
    !! delimiter of character data
  END SUBROUTINE obj_Initiate
END INTERFACE TxtFileInitiate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Resets a text file object
!
! This routine resets the object to its default state.
! It also clears the echo status and the echo unit.
!
! If `Delete` is true, the routine deletes the file on disk.
! Otherwise, it closes an open file.
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE TxtFileDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj, Delete)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: Delete
    !! If true, the routine deletes the file. Default is false.
  END SUBROUTINE obj_Deallocate
END INTERFACE TxtFileDeallocate

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `TxtFile_`
!
! The compiler calls this routine when a `TxtFile_` object goes out
! of scope. It calls `Deallocate` with its default options.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                              isValidRecord@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks if a line is a valid record
!
! This function returns true if `aline` counts as a record.
! A record is a line that holds data, or a line the options keep.
!
! 1. A blank line is valid, unless `ignoreBlank` is true.
! 2. A comment line is valid, unless `ignoreComment` is true.
!    A comment line starts with the comment symbol,
!    after any leading spaces.
! 3. Any other line is valid.
!
! The default comment symbol is the one given to `Initiate`.
! Without it, the symbol is `"#"`.
!
! Changes:
!
! - 2026-12-15: uses the comment symbol given to `Initiate`
!
! Returns:
!   ans : LOGICAL(LGT) - true if the line is a valid record
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/IsValidRecord_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsValidRecord(obj, aline, ignoreComment, ignoreBlank, &
                                    commentSymbol) RESULT(Ans)
    CLASS(TxtFile_), INTENT(IN) :: obj
    !! the text file object
    TYPE(String), INTENT(IN) :: aline
    !! the line to check
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, comment lines are not valid. Default is false.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, blank lines are not valid. Default is false.
    CHARACTER(1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    LOGICAL(LGT) :: ans
    !! true if the line is a valid record
  END FUNCTION obj_IsValidRecord
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetEchoStat@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Switches the echo on or off
!
! If the echo is on, each line read from the file is also written
! to the echo unit.
! Set the echo unit with [[obj_SetEchoUnit]] before you switch it on.
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/SetEchoStat_test_1.F90)
!
! See also: [[obj_GetEchoStat]]

INTERFACE
  MODULE SUBROUTINE obj_SetEchoStat(obj, bool)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    LOGICAL(LGT), INTENT(IN) :: bool
    !! true switches the echo on, false switches it off
  END SUBROUTINE obj_SetEchoStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetEchoUnit@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Sets the unit that receives the echoed lines
!
! Open the unit before you call this routine.
! A unit from `OPEN(NEWUNIT=)` is valid, although its number is negative.
! The unit must not be `stdout` or `stderr`.
! The value -1 means there is no echo unit.
!
! @note
! Only debug builds check the unit. For a wrong unit, they raise an error
! and leave the echo unit unchanged.
! @endnote
!
! Changes:
!
! - 2026-12-15: accepts any open unit, checks the unit in debug builds only
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/SetEchoUnit_test_1.F90)
! - [test 2](|classes|TxtFile/examples/SetEchoUnit_test_2.F90)
!   with a unit from `OPEN(NEWUNIT=)`
!
! See also: [[obj_GetEchoUnit]], [[obj_SetEchoStat]]

INTERFACE
  MODULE SUBROUTINE obj_SetEchoUnit(obj, unitno)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(I4B), INTENT(IN) :: unitno
    !! unit number of the echo: an open unit, or -1 for no echo unit
  END SUBROUTINE obj_SetEchoUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEchoUnit@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns the unit that receives the echoed lines
!
! The result is -1 if there is no echo unit.
!
! Returns:
!   ans : INTEGER(I4B) - echo unit number
!
! See also: [[obj_SetEchoUnit]]

INTERFACE
  MODULE PURE FUNCTION obj_GetEchoUnit(obj) RESULT(ans)
    CLASS(TxtFile_), INTENT(IN) :: obj
    !! the text file object
    INTEGER(I4B) :: ans
    !! echo unit number
  END FUNCTION obj_GetEchoUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                getTotalRecords@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-09
! summary: Returns the total number of records in a file
!
! This function counts the valid records of the file.
! It reads the file from the start and rewinds it before it returns.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The result is 0 if the file is not initiated, not open or not
! opened for reading.
!
! Returns:
!   ans : INTEGER(I4B) - number of valid records
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/GetTotalRecords_test_1.F90)
!
! See also: [[obj_GetTotalData]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE FUNCTION obj_GetTotalRecords(obj, ignoreComment, ignoreBlank, &
                                      commentSymbol) RESULT(Ans)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, comment lines are not counted. Default is false.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, blank lines are not counted. Default is false.
    CHARACTER(1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    INTEGER(I4B) :: ans
    !! number of valid records
  END FUNCTION obj_GetTotalRecords
END INTERFACE

!----------------------------------------------------------------------------
!                                                getTotalRecords@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-29
! summary: Returns the total number of data values in a file
!
! This function counts all data values of the valid records.
! It splits each valid record at `separator` and adds up the pieces.
! It reads the file from the start and rewinds it before it returns.
!
! The result is 0 if the file is not initiated, not open or not
! opened for reading.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Returns:
!   ans : INTEGER(I4B) - number of data values
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/GetTotalData_test_1.F90)
! - [default options](|classes|TxtFile/examples/Read_test_6.F90)
!
! See also: [[obj_GetTotalRecords]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE FUNCTION obj_GetTotalData(obj, ignoreComment, ignoreBlank, &
                                   commentSymbol, separator) RESULT(Ans)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
    INTEGER(I4B) :: ans
    !! number of data values
  END FUNCTION obj_GetTotalData
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalDataBounds@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-29
! summary: Returns the number of records and the most values in one record
!
! This function returns two numbers.
! The first is the number of valid records.
! The second is the largest number of values found in one valid record.
! It splits each record at `separator` to count its values.
! It reads the file from the start and rewinds it before it returns.
!
! The result is `[0, 0]` if the file is not initiated, not open or not
! opened for reading.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Returns:
!   ans : INTEGER(I4B), size 2 - number of valid records, then most
!   values in one record
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/GetTotalDataBounds_test_1.F90)
! - [default options](|classes|TxtFile/examples/Read_test_6.F90)
!
! See also: [[obj_GetTotalRecords]], [[obj_GetTotalData]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDataBounds(obj, ignoreComment, ignoreBlank, &
                                         commentSymbol, separator) RESULT(ans)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
    INTEGER(I4B) :: ans(2)
    !! number of valid records and largest number of values in a record
  END FUNCTION obj_GetTotalDataBounds
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEchoStat@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns the echo status
!
! The result is true if the echo is on.
! The default is false.
!
! Returns:
!   ans : LOGICAL(LGT) - echo status
!
! See also: [[obj_SetEchoStat]]

INTERFACE
  MODULE PURE FUNCTION obj_GetEchoStat(obj) RESULT(ans)
    CLASS(TxtFile_), INTENT(IN) :: obj
    !! the text file object
    LOGICAL(LGT) :: ans
    !! echo status
  END FUNCTION obj_GetEchoStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                       ReadLine@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads the next line of the file into a string
!
! This routine reads the next line of the file into `val`.
! It returns the line as it is, including comment and blank lines.
! It sets `val` to an empty string if the file is not open or at its
! end.
!
! At the end of the file, the routine sets the end-of-file flag of
! the object.
! If the echo is on, the routine also writes the line to the echo unit.
!
! If the read fails, the routine stops and returns a positive `iostat`.
! In debug mode it also raises an error.
!
! Changes:
!
! - 2026-12-15: removed the unused arguments `ignoreComment`,
!   `ignoreBlank`, `commentSymbol` and `separator`
! - 2026-12-15: a read error ends the routine, it no longer loops forever
! - 2026-12-15: `iomsg` returns the I/O message, not the status code
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/ReadLine_test_1.F90)
! - [test 2](|classes|TxtFile/examples/ReadLine_test_2.F90)
!   with a read error
!
! See also: [[obj_ReadLines]], [[obj_SetEchoStat]]

INTERFACE
  MODULE SUBROUTINE obj_ReadLine(obj, val, iostat, iomsg)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    TYPE(String), INTENT(OUT) :: val
    !! the line from the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last read, positive if the read failed
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
  END SUBROUTINE obj_ReadLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                       ReadLine@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads all valid records of the file into an array of strings
!
! This routine reads the valid records of the file into `val`.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! The routine allocates `val` with one element for each valid record.
!
! It reads from the current position of the file and does not
! rewind it. Call `REWIND` first to read the whole file.
!
! If a read fails, the routine stops and returns a positive `iostat`.
! In debug mode it also raises an error.
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/ReadLines_test_1.F90)
! - [read error](|classes|TxtFile/examples/ReadLine_test_2.F90)
!
! See also: [[obj_ReadLine]], [[obj_GetTotalRecords]]

INTERFACE
  MODULE SUBROUTINE obj_ReadLines(obj, val, iostat, iomsg, &
                                  ignoreComment, ignoreBlank, &
                                  commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! the valid records, one per element
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last read
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is false.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is false.
    CHARACTER(1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_ReadLines
END INTERFACE

!----------------------------------------------------------------------------
!                                                       ReadLine@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads the next line of the file into a character variable
!
! This routine reads the next line of the file into `val`.
! It returns the line as it is, including comment and blank lines.
! The routine cuts a line longer than `LEN(val)`.
!
! Changes:
!
! - 2026-12-15: removed the unused arguments `ignoreComment`,
!   `ignoreBlank`, `commentSymbol` and `separator`
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/ReadLine_test_1.F90)
!
! See also: [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read1(obj, val, iostat, iomsg)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    CHARACTER(*), INTENT(OUT) :: val
    !! the line from the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last read
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
  END SUBROUTINE obj_Read1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-29
! summary: Reads a boolean value from the next valid record
!
! This routine finds the next valid record and converts the whole
! record to a boolean value.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! Each call reads one record, so the record should hold one value.
!
! It starts at the current position of the file and does not
! rewind it. If the file has no valid record left, `val` keeps its
! value.
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Read_test_1.F90)
! - [test 5](|classes|TxtFile/examples/Read_test_5.F90)
!   without `iostat`
!
! See also: [[obj_Read5]], [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read2(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    LOGICAL(LGT), INTENT(INOUT) :: val
    !! the value from the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_Read2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads an 8-bit integer from the next valid record
!
! This routine finds the next valid record and converts the whole
! record to an `INT8` integer.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! Each call reads one record, so the record should hold one value.
!
! It starts at the current position of the file and does not
! rewind it. If the file has no valid record left, `val` keeps its
! value.
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Read_test_1.F90)
!
! See also: [[obj_Read4]], [[obj_Read5]], [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read3(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT8), INTENT(INOUT) :: val
    !! the value from the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_Read3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads a 16-bit integer from the next valid record
!
! This routine finds the next valid record and converts the whole
! record to an `INT16` integer.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! Each call reads one record, so the record should hold one value.
!
! It starts at the current position of the file and does not
! rewind it. If the file has no valid record left, `val` keeps its
! value.
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 5](|classes|TxtFile/examples/Read_test_5.F90)
!   without `iostat`
!
! See also: [[obj_Read3]], [[obj_Read5]], [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read4(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT16), INTENT(INOUT) :: val
    !! the value from the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_Read4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads a 32-bit integer from the next valid record
!
! This routine finds the next valid record and converts the whole
! record to an `INT32` integer.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! Each call reads one record, so the record should hold one value.
!
! It starts at the current position of the file and does not
! rewind it. If the file has no valid record left, `val` keeps its
! value.
!
! @note
! `iostat` is not optional here. Child types extend the generic `Read`
! with a routine that takes one optional integer. The two routines would
! be ambiguous.
! @endnote
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Read_test_1.F90)
! - [test 6](|classes|TxtFile/examples/Read_test_6.F90)
!   with default options
!
! See also: [[obj_Read3]], [[obj_Read4]], [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read5(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT32), INTENT(INOUT) :: val
    !! the value from the file
    INTEGER(I4B), INTENT(OUT) :: iostat
    !! I/O status code of the last line read, not optional
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_Read5
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads a 64-bit integer from the next valid record
!
! This routine finds the next valid record and converts the whole
! record to an `INT64` integer.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! Each call reads one record, so the record should hold one value.
!
! It starts at the current position of the file and does not
! rewind it. If the file has no valid record left, `val` keeps its
! value.
!
! @note
! `iostat` is not optional here, for the reason given in
! [[obj_Read5]].
! @endnote
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Read_test_1.F90)
!
! See also: [[obj_Read5]], [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read6(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT64), INTENT(INOUT) :: val
    !! the value from the file
    INTEGER(I4B), INTENT(OUT) :: iostat
    !! I/O status code of the last line read, not optional
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_Read6
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads a 32-bit real number from the next valid record
!
! This routine finds the next valid record and converts the whole
! record to a `REAL32` number.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! Each call reads one record, so the record should hold one value.
!
! It starts at the current position of the file and does not
! rewind it. If the file has no valid record left, `val` keeps its
! value.
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Read_test_1.F90)
!
! See also: [[obj_Read8]], [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read7(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    REAL(REAL32), INTENT(INOUT) :: val
    !! the value from the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_Read7
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads a 64-bit real number from the next valid record
!
! This routine finds the next valid record and converts the whole
! record to a `REAL64` number.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
! Each call reads one record, so the record should hold one value.
!
! It starts at the current position of the file and does not
! rewind it. If the file has no valid record left, `val` keeps its
! value.
!
! Changes:
!
! - 2026-12-15: removed the unused argument `separator`
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Read_test_1.F90)
! - [test 5](|classes|TxtFile/examples/Read_test_5.F90)
!   without `iostat`
!
! See also: [[obj_Read7]], [[obj_ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Read8(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    REAL(REAL64), INTENT(INOUT) :: val
    !! the value from the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
  END SUBROUTINE obj_Read8
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads all values of the file into an `IntVector_` object
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INTEGER(I4B)` value.
! All values go into one `IntVector_`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! initiates `val` with that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 3](|classes|TxtFile/examples/Read_test_3.F90)
! - [test 6](|classes|TxtFile/examples/Read_test_6.F90)
!   with default options
!
! See also: [[obj_Read18]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read13(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    TYPE(IntVector_), INTENT(INOUT) :: val
    !! all values of the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read13
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Reads all values of the file into a `RealVector_` object
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to a
! `REAL(DFP)` value.
! All values go into one `RealVector_`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! initiates `val` with that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 3](|classes|TxtFile/examples/Read_test_3.F90)
!
! See also: [[obj_Read13]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read18(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    TYPE(RealVector_), INTENT(INOUT) :: val
    !! all values of the file
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read18
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-29
! summary: Reads all values of the file into an array of booleans
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to a
! boolean value.
! The values go into `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! reallocates `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 2](|classes|TxtFile/examples/Read_test_2.F90)
!
! See also: [[obj_Read2]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read15(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! all values of the file, `SIZE(val)` is the number of values
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read15
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads all values of the file into an array of 8-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT8` integer.
! The values go into `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! reallocates `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 2](|classes|TxtFile/examples/Read_test_2.F90)
!
! See also: [[obj_Read3]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read9(obj, val, iostat, iomsg, &
                              ignoreComment, ignoreBlank, &
                              commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! all values of the file, `SIZE(val)` is the number of values
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read9
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads all values of the file into an array of 16-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT16` integer.
! The values go into `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! reallocates `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 2](|classes|TxtFile/examples/Read_test_2.F90)
!
! See also: [[obj_Read4]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read10(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! all values of the file, `SIZE(val)` is the number of values
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read10
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads all values of the file into an array of 32-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT32` integer.
! The values go into `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! reallocates `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 2](|classes|TxtFile/examples/Read_test_2.F90)
! - [test 6](|classes|TxtFile/examples/Read_test_6.F90)
!   with default options
!
! See also: [[obj_Read5]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read11(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! all values of the file, `SIZE(val)` is the number of values
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read11
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads all values of the file into an array of 64-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT64` integer.
! The values go into `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! reallocates `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 2](|classes|TxtFile/examples/Read_test_2.F90)
!
! See also: [[obj_Read6]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read12(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! all values of the file, `SIZE(val)` is the number of values
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read12
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads all values of the file into an array of 32-bit reals
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to a
! `REAL32` number.
! The values go into `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! reallocates `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! See also: [[obj_Read7]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read16(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! all values of the file, `SIZE(val)` is the number of values
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read16
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads all values of the file into an array of 64-bit reals
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to a
! `REAL64` number.
! The values go into `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the values in the file. It then
! reallocates `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 2](|classes|TxtFile/examples/Read_test_2.F90)
!
! See also: [[obj_Read8]], [[obj_GetTotalData]]

INTERFACE
  MODULE SUBROUTINE obj_Read17(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! all values of the file, `SIZE(val)` is the number of values
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read17
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads each record of the file into one `IntVector_` element
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! integer.
! Record `i` becomes the element `val(i)`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the valid records. It then reallocates
! `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 3](|classes|TxtFile/examples/Read_test_3.F90)
! - [test 6](|classes|TxtFile/examples/Read_test_6.F90)
!   with default options
!
! See also: [[obj_Read13]], [[obj_GetTotalRecords]]

INTERFACE
  MODULE SUBROUTINE obj_Read14(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    TYPE(IntVector_), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! one element per valid record, `SIZE(val)` is the number of records
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read14
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads each record of the file into one `RealVector_` element
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to a
! real number.
! Record `i` becomes the element `val(i)`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first counts the valid records. It then reallocates
! `val` to that size, so `val` loses its old content.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 3](|classes|TxtFile/examples/Read_test_3.F90)
!
! See also: [[obj_Read18]], [[obj_GetTotalRecords]]

INTERFACE
  MODULE SUBROUTINE obj_Read19(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    TYPE(RealVector_), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! one element per valid record, `SIZE(val)` is the number of records
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read19
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads the values of the file into a matrix of 8-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT8` integer.
! Record `i` fills row `i` of `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first finds the number of valid records and the most
! values in one record. It then reallocates `val` to that shape, so
! `val` loses its old content.
! A record with fewer values fills the first entries of its row.
! The remaining entries of that row are zero.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! See also: [[obj_Read3]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE SUBROUTINE obj_Read20(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: val(:, :)
    !! values of the file, `val(i, j)` is value `j` of record `i`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read20
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads the values of the file into a matrix of 16-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT16` integer.
! Record `i` fills row `i` of `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first finds the number of valid records and the most
! values in one record. It then reallocates `val` to that shape, so
! `val` loses its old content.
! A record with fewer values fills the first entries of its row.
! The remaining entries of that row are zero.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! See also: [[obj_Read4]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE SUBROUTINE obj_Read21(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: val(:, :)
    !! values of the file, `val(i, j)` is value `j` of record `i`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read21
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads the values of the file into a matrix of 32-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT32` integer.
! Record `i` fills row `i` of `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first finds the number of valid records and the most
! values in one record. It then reallocates `val` to that shape, so
! `val` loses its old content.
! A record with fewer values fills the first entries of its row.
! The remaining entries of that row are zero.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 4](|classes|TxtFile/examples/Read_test_4.F90)
! - [test 6](|classes|TxtFile/examples/Read_test_6.F90)
!   with default options
!
! See also: [[obj_Read5]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE SUBROUTINE obj_Read22(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: val(:, :)
    !! values of the file, `val(i, j)` is value `j` of record `i`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read22
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads the values of the file into a matrix of 64-bit integers
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to an
! `INT64` integer.
! Record `i` fills row `i` of `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first finds the number of valid records and the most
! values in one record. It then reallocates `val` to that shape, so
! `val` loses its old content.
! A record with fewer values fills the first entries of its row.
! The remaining entries of that row are zero.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! See also: [[obj_Read6]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE SUBROUTINE obj_Read23(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: val(:, :)
    !! values of the file, `val(i, j)` is value `j` of record `i`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read23
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads the values of the file into a matrix of 32-bit reals
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to a
! `REAL32` number.
! Record `i` fills row `i` of `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first finds the number of valid records and the most
! values in one record. It then reallocates `val` to that shape, so
! `val` loses its old content.
! A record with fewer values fills the first entries of its row.
! The remaining entries of that row are zero.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! See also: [[obj_Read7]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE SUBROUTINE obj_Read24(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: val(:, :)
    !! values of the file, `val(i, j)` is value `j` of record `i`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read24
END INTERFACE

!----------------------------------------------------------------------------
!                                                           read@ReadMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Reads the values of the file into a matrix of 64-bit reals
!
! This routine reads every valid record of the file.
! It splits each record at `separator` and converts each piece to a
! `REAL64` number.
! Record `i` fills row `i` of `val`, in file order.
! See [[obj_IsValidRecord]] for the rules that make a line valid.
!
! The routine first finds the number of valid records and the most
! values in one record. It then reallocates `val` to that shape, so
! `val` loses its old content.
! A record with fewer values fills the first entries of its row.
! The remaining entries of that row are zero.
!
! Changes:
!
! - 2026-12-15: skips comment and blank lines by default
!
! Examples
!
! - [test 4](|classes|TxtFile/examples/Read_test_4.F90)
!
! See also: [[obj_Read8]], [[obj_GetTotalDataBounds]]

INTERFACE
  MODULE SUBROUTINE obj_Read25(obj, val, iostat, iomsg, &
                               ignoreComment, ignoreBlank, &
                               commentSymbol, separator)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: val(:, :)
    !! values of the file, `val(i, j)` is value `j` of record `i`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last line read
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreComment
    !! If true, the routine skips comment lines. Default is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: ignoreBlank
    !! If true, the routine skips blank lines. Default is true.
    CHARACTER(len=1), OPTIONAL, INTENT(IN) :: commentSymbol
    !! Symbol that starts a comment. Default is `obj%comment`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! Text that separates the values in a record.
    !! Default is `obj%separator`.
  END SUBROUTINE obj_Read25
END INTERFACE

!----------------------------------------------------------------------------
!                                       ConvertMarkdownToSource@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-07
! summary: Copies the code blocks of a markdown file into a source file
!
! This routine reads the markdown file `obj` from its current position
! to the end. It writes the lines of the code blocks of language `lang`
! to `outfile`. It ignores all other text.
!
! A code block starts and ends with a line that begins with three
! backticks, after any leading spaces. The opening line must contain
! the name `lang`. The routine skips blocks of other languages.
!
! The routine writes every line inside a block, also the empty lines.
! It does not write the opening line and the closing line.
!
! @note
! `obj` must be open with read access. `outfile` must be open with
! write access. Otherwise a debug build raises an error.
! @endnote
!
! Changes:
!
! - 2026-12-15: keeps the empty lines of a block
! - 2026-12-15: adds no empty line for the opening line
! - 2026-12-15: accepts spaces before the backticks
! - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/ConvertMarkdownToSource_test_1.F90)
! - [test 2](|classes|TxtFile/examples/ConvertMarkdownToSource_test_2.F90)
!   with empty lines and an indented block

INTERFACE
  MODULE SUBROUTINE obj_ConvertMarkdownToSource(obj, outfile, lang)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the markdown file, open for reading
    TYPE(TxtFile_), INTENT(INOUT) :: outfile
    !! the source file that receives the code, open for writing
    CHARACTER(*), OPTIONAL, INTENT(IN) :: lang
    !! language of the code blocks to copy. Default is `"fortran"`.
  END SUBROUTINE obj_ConvertMarkdownToSource
END INTERFACE

!----------------------------------------------------------------------------
!                                                     WriteLine@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Writes an empty line to the file
!
! This routine writes an end-of-line mark. If the last write left the
! line open with `advance="NO"`, it ends that line. Otherwise it adds
! an empty line.
!
! The binding `nextRow` is another name for `WriteBlank`.
!
! @note
! `obj` must be open with write access. Otherwise a debug build raises an
! error.
! @endnote
!
! Changes:
!
! - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/WriteLine_test_1.F90)
!
! See also: [[obj_WriteLine]]

INTERFACE
  MODULE SUBROUTINE obj_WriteBlank(obj)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
  END SUBROUTINE obj_WriteBlank
END INTERFACE

!----------------------------------------------------------------------------
!                                                     WriteLine@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Writes a string as one line of the file
!
! This routine writes `val` to the file.
!
! If `advance` is `"YES"` or absent, the routine ends the line after
! `val`. Any other value of `advance` leaves the line open. The routine
! then writes the separator of the file after `val`. The default
! separator is a space.
!
! Changes:
!
! - 2026-12-15: a space separator is also written after `val`
!
! This routine is also available through the generic name
! `TxtFileWrite` and the binding `WriteLine`.
!
! @note
! `obj` must be open with write access. Otherwise a debug build raises an
! error.
! @endnote
! - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/WriteLine_test_1.F90)
!
! See also: [[obj_WriteLines]], [[obj_Write1]], [[obj_WriteBlank]]

INTERFACE TxtFileWrite
  MODULE SUBROUTINE obj_WriteLine(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    TYPE(String), INTENT(IN) :: val
    !! the text to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_WriteLine
END INTERFACE TxtFileWrite

!----------------------------------------------------------------------------
!                                                     WriteLine@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Writes an array of strings, one line for each element
!
! This routine writes the elements of `val` to the file in order.
! Each element becomes one line.
!
! If `advance` is `"NO"`, the routine does not end the lines. The
! elements then follow each other on the same line, with no separator.
!
! This routine is also available through the generic name
! `TxtFileWrite` and the binding `WriteLines`.
!
! @note
! `obj` must be open with write access. Otherwise a debug build raises an
! error.
! @endnote
!
! Changes:
!
! - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/WriteLine_test_1.F90)
!
! See also: [[obj_WriteLine]]

INTERFACE TxtFileWrite
  MODULE SUBROUTINE obj_WriteLines(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    TYPE(String), INTENT(IN) :: val(:)
    !! the lines to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the last write
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends each line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_WriteLines
END INTERFACE TxtFileWrite

!----------------------------------------------------------------------------
!                                                     WriteLine@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Writes a character string as one line of the file
!
! This routine does the same as [[obj_WriteLine]], but `val` is a
! character string. If `advance` is `"YES"` or absent, the routine ends
! the line after `val`. Any other value leaves the line open and writes
! the separator of the file after `val`.
!
! This routine is also available through the generic name
! `TxtFileWrite` and the binding `WRITE`.
!
! @note
! `obj` must be open with write access. Otherwise a debug build raises an
! error.
! @endnote
!
! Changes:
!
! - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/WriteLine_test_1.F90)
!
! See also: [[obj_WriteLine]]

INTERFACE TxtFileWrite
  MODULE SUBROUTINE obj_Write1(obj, val, iostat, iomsg, &
&  advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    CHARACTER(*), INTENT(IN) :: val
    !! the text to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write1
END INTERFACE TxtFileWrite

!----------------------------------------------------------------------------
!                                                         Write@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-20
! summary: Writes numbers, vectors and arrays of vectors to the file
!
! This group holds five kinds of routines.
!
! 1. Scalar routines for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32`
!    and `REAL64`. They write `val` as one line.
! 2. Routines for rank-1 arrays of the same types. They write the
!    values as a row or as a column.
! 3. `obj_Write14` and `obj_Write20`. They write the values of an
!    `IntVector_` or a `RealVector_` object like an array.
! 4. `obj_Write15` and `obj_Write21`. They write each element of an
!    array of vector objects as one row.
! 5. Routines for rank-2 arrays of the same types. They write the
!    matrix by rows or by columns.
!
! The scalar routines convert `val` to text and write it as one line.
! If `advance` is `"YES"` or absent, the routine ends the line after
! `val`. Any other value leaves the line open and writes the separator
! of the file after `val`.
!
! The rank-1 routines use the first letter of `orient`, in any case.
! With `"ROW"` they write all values on one line, split by the
! separator of the file. With `"COL"` or `"TRANSPOSE"` they write one
! value for each line. The default is `"COL"`. Any other `orient`
! writes nothing.
!
! `obj_Write14` and `obj_Write20` pass `orient` on to the array
! routine. They write nothing if `val` is not initiated.
!
! `obj_Write15` and `obj_Write21` have no `orient` argument. They
! write element `val(i)` as row `i`.
!
! The routines for `IntVector_` write the first `tsize` values. They
! do not write the unused part of the storage.
!
! All routines are also available through the generic name
! `TxtFileWrite`. The bindings are private; call them with `WRITE`:
!
! - scalars: `Write2` to `Write5` (integer), `Write16` and `Write17`
!   (real)
! - vectors: `Write6` to `Write9` (integer), `Write18` and `Write19`
!   (real)
! - matrices: `Write10` to `Write13` (integer), `Write22` and `Write23`
!   (real)
! - vector objects: `Write14` (`IntVector_`), `Write20` (`RealVector_`)
! - arrays of vector objects: `Write15` (`IntVector_`), `Write21`
!   (`RealVector_`)
!
! The matrix routines write each line with the separator of the file
! between the values. With `"ROW"` they write row `i` of `val` as line
! `i`. With `"COL"` or `"TRANSPOSE"` they write column `j` as line `j`;
! the file then holds the transpose. The default is `"ROW"`, so `Read`
! gives back the same matrix. The `advance` argument applies to every
! line.
!
! @note
! `obj` must be open with write access. Otherwise a debug build raises an
! error.
! @endnote
!
! Changes:
!
! - 2026-12-15: removed the unused argument `orient` from the routines
!   for scalars and for arrays of vector objects
! - 2026-12-15: the routines for `IntVector_` skip the unused storage
! - 2026-12-15: the default `orient` of the matrix routines is `"ROW"`;
!   it was `"COL"`
! - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|TxtFile/examples/Write_test_1.F90)
!   with integer and real scalars
! - [test 2](|classes|TxtFile/examples/Write_test_2.F90)
!   with vectors, vector objects and arrays of vector objects
! - [test 3](|classes|TxtFile/examples/Write_test_3.F90)
!   with matrices, written by rows and by columns
! - [test 4](|classes|TxtFile/examples/Write_test_4.F90)
!   with several scalars on one line
! - [test 5](|classes|TxtFile/examples/Write_test_5.F90)
!   with `IntVector_` objects that have unused storage
!
! See also: [[obj_WriteLine]]

INTERFACE TxtFileWrite
  MODULE SUBROUTINE obj_Write2(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT8), INTENT(IN) :: val
    !! the number to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write2

  MODULE SUBROUTINE obj_Write3(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT16), INTENT(IN) :: val
    !! the number to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write3

  MODULE SUBROUTINE obj_Write4(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT32), INTENT(IN) :: val
    !! the number to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write4

  MODULE SUBROUTINE obj_Write5(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT64), INTENT(IN) :: val
    !! the number to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write5

  MODULE SUBROUTINE obj_Write14(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    TYPE(IntVector_), INTENT(IN) :: val
    !! the vector object to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write14

  MODULE SUBROUTINE obj_Write16(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    REAL(REAL32), INTENT(IN) :: val
    !! the number to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write16

  MODULE SUBROUTINE obj_Write17(obj, val, iostat, iomsg, advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    REAL(REAL64), INTENT(IN) :: val
    !! the number to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write17

  MODULE SUBROUTINE obj_Write20(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    TYPE(RealVector_), INTENT(IN) :: val
    !! the vector object to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write20

  MODULE SUBROUTINE obj_Write6(obj, val, iostat, iomsg, &
                               advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT8), INTENT(IN) :: val(:)
    !! the values to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write6

  MODULE SUBROUTINE obj_Write7(obj, val, iostat, iomsg, &
                               advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT16), INTENT(IN) :: val(:)
    !! the values to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write7

  MODULE SUBROUTINE obj_Write8(obj, val, iostat, iomsg, &
                               advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT32), INTENT(IN) :: val(:)
    !! the values to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write8

  MODULE SUBROUTINE obj_Write9(obj, val, iostat, iomsg, &
                               advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT64), INTENT(IN) :: val(:)
    !! the values to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write9

  MODULE SUBROUTINE obj_Write18(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    REAL(REAL32), INTENT(IN) :: val(:)
    !! the values to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write18

  MODULE SUBROUTINE obj_Write19(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    REAL(REAL64), INTENT(IN) :: val(:)
    !! the values to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes one line. `"COL"` or `"TRANSPOSE"` writes one
    !! value for each line. Default is `"COL"`.
  END SUBROUTINE obj_Write19

  MODULE SUBROUTINE obj_Write15(obj, val, iostat, iomsg, &
                                advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    TYPE(IntVector_), INTENT(IN) :: val(:)
    !! the vector objects to write, one row for each element
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write15

  MODULE SUBROUTINE obj_Write21(obj, val, iostat, iomsg, &
                                advance)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    TYPE(RealVector_), INTENT(IN) :: val(:)
    !! the vector objects to write, one row for each element
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends the line, `"NO"` keeps it open. Default is `"YES"`.
  END SUBROUTINE obj_Write21

  MODULE SUBROUTINE obj_Write10(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT8), INTENT(IN) :: val(:, :)
    !! the matrix to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends each line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes row `i` as line `i`.
    !! `"COL"` or `"TRANSPOSE"` writes column `j` as line `j`.
    !! Default is `"ROW"`. Any other value writes nothing.
  END SUBROUTINE obj_Write10

  MODULE SUBROUTINE obj_Write11(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT16), INTENT(IN) :: val(:, :)
    !! the matrix to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends each line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes row `i` as line `i`.
    !! `"COL"` or `"TRANSPOSE"` writes column `j` as line `j`.
    !! Default is `"ROW"`. Any other value writes nothing.
  END SUBROUTINE obj_Write11

  MODULE SUBROUTINE obj_Write12(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT32), INTENT(IN) :: val(:, :)
    !! the matrix to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends each line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes row `i` as line `i`.
    !! `"COL"` or `"TRANSPOSE"` writes column `j` as line `j`.
    !! Default is `"ROW"`. Any other value writes nothing.
  END SUBROUTINE obj_Write12

  MODULE SUBROUTINE obj_Write13(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    INTEGER(INT64), INTENT(IN) :: val(:, :)
    !! the matrix to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends each line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes row `i` as line `i`.
    !! `"COL"` or `"TRANSPOSE"` writes column `j` as line `j`.
    !! Default is `"ROW"`. Any other value writes nothing.
  END SUBROUTINE obj_Write13

  MODULE SUBROUTINE obj_Write22(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    REAL(REAL32), INTENT(IN) :: val(:, :)
    !! the matrix to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends each line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes row `i` as line `i`.
    !! `"COL"` or `"TRANSPOSE"` writes column `j` as line `j`.
    !! Default is `"ROW"`. Any other value writes nothing.
  END SUBROUTINE obj_Write22

  MODULE SUBROUTINE obj_Write23(obj, val, iostat, iomsg, &
                                advance, orient)
    CLASS(TxtFile_), INTENT(INOUT) :: obj
    !! the text file object, open for writing
    REAL(REAL64), INTENT(IN) :: val(:, :)
    !! the matrix to write
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: iostat
    !! I/O status code of the write
    CHARACTER(LEN=*), OPTIONAL, INTENT(OUT) :: iomsg
    !! the I/O message, set if `iostat` is not zero
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: advance
    !! `"YES"` ends each line, `"NO"` keeps it open. Default is `"YES"`.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: orient
    !! `"ROW"` writes row `i` as line `i`.
    !! `"COL"` or `"TRANSPOSE"` writes column `j` as line `j`.
    !! Default is `"ROW"`. Any other value writes nothing.
  END SUBROUTINE obj_Write23

END INTERFACE TxtFileWrite

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TxtFile_Class
