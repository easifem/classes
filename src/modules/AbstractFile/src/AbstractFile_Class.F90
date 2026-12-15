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
! date: 2021-05-02
! summary: Abstract base type for files
!
! This module defines `AbstractFile_`, the base type of all file types.
! The extended types are, for example, [[FortranFile_]], [[HDF5File_]],
! and [[XMLFile_]].
!
! `AbstractFile_` stores the path, name, and extension of a file.
! It also stores the state of the file. The state tells whether the
! file is open, and whether it has read or write access.
! The module provides methods to get and set all these values.
!
! The extended types implement `Open`, `Close`, and `Delete`.
! The module declares them as deferred bindings.
!
! The module follows the `FileType_Base.F90` of the Futility package.
! Its source is at
! https://github.com/CASL/Futility/blob/master/src/FileType_Base.F90.
! We adapted it to the code standard of the easifem library.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix

MODULE AbstractFile_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

INTEGER(I4B), PARAMETER :: maxStrLen = 256

PUBLIC :: AbstractFile_
PUBLIC :: AbstractFilePointer_
PUBLIC :: AbstractFileDeallocate

!----------------------------------------------------------------------------
!                                                             AbstractFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-02
! summary: Abstract file type, base of all file types
!
! The full name of a file has three parts: `path`, `fileName`, and
! `ext`. The extension starts with a dot, for example `.txt`. The
! extended type decides how the parts form the full name. For
! example, [[FortranFile_]] uses `path // fileName // ext`. There the
! path ends with the directory separator, for example `./`. The
! components `pathlen`, `fnamelen`, and `extlen` hold the lengths of
! the parts without trailing blanks.
!
! Four logical components hold the state of the file.
! `openstat` is true if the file is open.
! `EOFstat` is true at the end of the file.
! `readstat` and `writestat` are true if the file has read or write
! access.
!
! In a debug build, some Set methods raise an error for an open file.
! These are the methods for the path, name, extension, read status,
! and write status. The method for the end of file status raises an
! error for a closed file.
!
! The type has no initialization method of its own. Extended types
! set the components with the Set methods, often in `Initiate`.
! [[AbstractFileDeallocate]] resets them.
!
! The extended types must provide `Open`, `Close`, and `Delete`.
! See [[obj_Open]], [[obj_Close]], and [[obj_Delete]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix

TYPE, ABSTRACT :: AbstractFile_
  PRIVATE
  INTEGER(I4B) :: pathlen = 0
  !! length of the path of the file
  INTEGER(I4B) :: fnamelen = 0
  !! length of the file name (without extension)
  INTEGER(I4B) :: extlen = 0
  !! length of the file name extension
  TYPE(String) :: path
  !! path of the file, the directory part of the full name
  TYPE(String) :: fileName
  !! name of the file (without the file extension)
  TYPE(String) :: ext
  !! extension of the file name, including the dot
  LOGICAL(LGT) :: openstat = .FALSE.
  !! true if the file is open
  LOGICAL(LGT) :: EOFstat = .FALSE.
  !! true at the end of the file
  LOGICAL(LGT) :: readstat = .FALSE.
  !! true if the file has read access
  LOGICAL(LGT) :: writestat = .FALSE.
  !! true if the file has write access
CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => AbstractFileDeallocate
  !! Reset the path, name, extension, and status of the file

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetFilePath => obj_SetFilePath
  !! Set the path of the file
  PROCEDURE, PUBLIC, PASS(obj) :: SetFileName => obj_SetFileName
  !! Set the name of the file (without extension)
  PROCEDURE, PUBLIC, PASS(obj) :: SetFileExt => obj_SetFileExt
  !! Set the extension of the file
  PROCEDURE, PUBLIC, PASS(obj) :: SetEOFStat => obj_SetEOFStat
  !! Set the end of file status
  PROCEDURE, PUBLIC, PASS(obj) :: SetOpenStat => obj_SetOpenStat
  !! Set the open status
  PROCEDURE, PUBLIC, PASS(obj) :: SetReadStat => obj_SetReadStat
  !! Set the read access status
  PROCEDURE, PUBLIC, PASS(obj) :: SetWriteStat => obj_SetWriteStat
  !! Set the write access status

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetFilePath => obj_GetFilePath
  !! Returns the path of the file
  PROCEDURE, PUBLIC, PASS(obj) :: GetFileName => obj_GetFileName
  !! Returns the name of the file (without extension)
  PROCEDURE, PUBLIC, PASS(obj) :: GetFileExt => obj_GetFileExt
  !! Returns the extension of the file
  PROCEDURE, PUBLIC, PASS(obj) :: GetFileParts => obj_GetFileParts
  !! Returns the path, name, and extension of the file

  ! GET:
  ! @EnquireMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsOpen => obj_IsOpen
  !! Returns true if the file is open
  PROCEDURE, PUBLIC, PASS(obj) :: IsEOF => obj_IsEOF
  !! Returns true at the end of the file
  PROCEDURE, PUBLIC, PASS(obj) :: IsRead => obj_IsRead
  !! Returns true if the file has read access
  PROCEDURE, PUBLIC, PASS(obj) :: IsWrite => obj_IsWrite
  !! Returns true if the file has write access

  ! SET:
  ! Deferred Methods
  PROCEDURE(obj_Open), PUBLIC, DEFERRED, PASS(obj) :: OPEN
  !! Open the file (deferred)
  PROCEDURE(obj_Close), PUBLIC, DEFERRED, PASS(obj) :: CLOSE
  !! Close the file (deferred)
  PROCEDURE(obj_Delete), PUBLIC, DEFERRED, PASS(obj) :: Delete
  !! Delete the file (deferred)
END TYPE AbstractFile_

!----------------------------------------------------------------------------
!                                                       AbstractFilePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-02
! summary: Container of a pointer to `AbstractFile_`
!
! Holds one pointer to a file of any extended type of
! [[AbstractFile_]]. Use it to build arrays of files of different
! types.
!
! Changes:
!   - 2026-10-27: docs

TYPE :: AbstractFilePointer_
  CLASS(AbstractFile_), POINTER :: ptr => NULL()
  !! pointer to a file
END TYPE AbstractFilePointer_

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Reset the path, name, extension, and status of the file
!
! Resets `obj` to its empty state.
!
! 1. The path, name, and extension become empty strings.
! 2. Their stored lengths become zero.
! 3. The open, end of file, read, and write statuses become false.
!
! The file is not closed or deleted. The argument `Delete` is not
! used here.
!
! Extended types override the `Deallocate` binding. They close or
! delete the file first, and then call `AbstractFileDeallocate`.
!
! Changes:
!   - 2026-10-27: docs
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/Deallocate_test_1.F90)
! - [test 2](|classes|AbstractFile/examples/Deallocate_test_2.F90)
!   with the parts set by the Set methods
!
! See also: [[FortranFile_]]

INTERFACE
  MODULE SUBROUTINE AbstractFileDeallocate(obj, Delete)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: Delete
    !! not used here; extended types use it to delete the file
  END SUBROUTINE AbstractFileDeallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetFilePath@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Set the path of the file
!
! Stores the path `path` and its length without trailing blanks.
!
! The extended type decides how the path forms the full name. For
! example, [[FortranFile_]] uses `path // fileName // ext`. There the
! path must end with the directory separator, for example
! `./output/`.
!
! In a debug build, the routine raises an error if the file is open.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetFilePath_test_1.F90)
!
! See also: [[obj_SetFileName]], [[obj_SetFileExt]],
! [[obj_GetFilePath]], [[obj_GetFileParts]]

INTERFACE
  MODULE SUBROUTINE obj_SetFilePath(obj, path)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    TYPE(String), INTENT(IN) :: path
    !! path of the file
  END SUBROUTINE obj_SetFilePath
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetFileName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Set the name of the file (without extension)
!
! Stores the file name `fileName` and its length without trailing
! blanks. The name holds neither the path nor the extension.
!
! In a debug build, the routine raises an error if the file is open.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetFileName_test_1.F90)
!
! See also: [[obj_SetFilePath]], [[obj_GetFileName]]

INTERFACE
  MODULE SUBROUTINE obj_SetFileName(obj, fileName)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    TYPE(String), INTENT(IN) :: fileName
    !! name of the file without extension
  END SUBROUTINE obj_SetFileName
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetFileExt@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Set the extension of the file
!
! Stores the extension `ext` and its length without trailing blanks.
! The extension includes the dot, for example `.txt`.
!
! In a debug build, the routine raises an error if the file is open.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetFileName_test_1.F90)
!   sets the name, then the extension
!
! See also: [[obj_SetFilePath]], [[obj_GetFileExt]]

INTERFACE
  MODULE SUBROUTINE obj_SetFileExt(obj, Ext)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    TYPE(String), INTENT(IN) :: Ext
    !! extension of the file, including the dot
  END SUBROUTINE obj_SetFileExt
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetEOFStat@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Set the end of file status of the file
!
! Sets the end of file status of `obj` to `STAT`.
! The file itself is not changed.
!
! Open the file before you call this routine. In a debug build, the
! routine raises an error if the file is not open.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!   - 2026-12-15: debug builds raise an error for a closed file
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetEOFStat_test_1.F90)
!
! See also: [[obj_IsEOF]], [[obj_IsOpen]]

INTERFACE
  MODULE SUBROUTINE obj_SetEOFStat(obj, STAT)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    LOGICAL(LGT), INTENT(IN) :: STAT
    !! end of file status
  END SUBROUTINE obj_SetEOFStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetOpenStat@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Set the open status of the file
!
! Sets the open status of `obj` to `STAT`.
! This changes the flag that `IsOpen` returns.
! It does not open or close the file.
!
! The `Open` and `Close` methods of the extended types call this
! routine.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetOpenStat_test_1.F90)
!
! See also: [[obj_IsOpen]]

INTERFACE
  MODULE SUBROUTINE obj_SetOpenStat(obj, STAT)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    LOGICAL(LGT), INTENT(IN) :: STAT
    !! open status
  END SUBROUTINE obj_SetOpenStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetReadStat@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Set the read access status of the file
!
! Sets the read access status of `obj` to `STAT`.
! The file itself is not changed.
!
! In a debug build, the routine raises an error if the file is open.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetReadStat_test_1.F90)
!
! See also: [[obj_SetWriteStat]], [[obj_IsRead]]

INTERFACE
  MODULE SUBROUTINE obj_SetReadStat(obj, STAT)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    LOGICAL(LGT), INTENT(IN) :: STAT
    !! read access status
  END SUBROUTINE obj_SetReadStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetWriteStat@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Set the write access status of the file
!
! Sets the write access status of `obj` to `STAT`.
! The file itself is not changed.
!
! In a debug build, the routine raises an error if the file is open.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetWriteStat_test_1.F90)
!
! See also: [[obj_SetReadStat]], [[obj_IsWrite]]

INTERFACE
  MODULE SUBROUTINE obj_SetWriteStat(obj, STAT)
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
    LOGICAL(LGT), INTENT(IN) :: STAT
    !! write access status
  END SUBROUTINE obj_SetWriteStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetFilePath@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns the path of the file
!
! Returns the path of the file.
! This is the path you give to [[obj_SetFilePath]].
! It is empty until you set it.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Returns:
!   path : TYPE(String) - path of the file
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/GetFileParts_test_1.F90)
!   calls `GetFilePath` and the other Get methods
!
! See also: [[obj_GetFileParts]], [[obj_SetFilePath]]

INTERFACE
  MODULE FUNCTION obj_GetFilePath(obj) RESULT(path)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    TYPE(String) :: path
    !! path of the file
  END FUNCTION obj_GetFilePath
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetFileName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns the name of the file (without extension)
!
! Returns the name of the file without path and extension.
! This is the name you give to [[obj_SetFileName]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Returns:
!   `fileName` : TYPE(String) - name of the file without path and
!     extension
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/GetFileParts_test_1.F90)
!   calls `GetFileName` and the other Get methods
!
! See also: [[obj_GetFileParts]], [[obj_SetFileName]]

INTERFACE
  MODULE FUNCTION obj_GetFileName(obj) RESULT(fileName)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    TYPE(String) :: fileName
    !! name of the file without path and extension
  END FUNCTION obj_GetFileName
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetFileExt@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns the extension of the file
!
! Returns the extension of the file, including the dot.
! This is the extension you give to [[obj_SetFileExt]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Returns:
!   Ext : TYPE(String) - extension of the file, including the dot
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/GetFileParts_test_1.F90)
!   calls `GetFileExt` and the other Get methods
!
! See also: [[obj_GetFileParts]], [[obj_SetFileExt]]

INTERFACE
  MODULE FUNCTION obj_GetFileExt(obj) RESULT(Ext)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    TYPE(String) :: Ext
    !! extension of the file, including the dot
  END FUNCTION obj_GetFileExt
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFileParts@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns the path, name, and extension of the file
!
! Returns the path, the name, and the extension of the file in one
! call. These are the three parts stored by the Set methods.
! A part you never set is an empty string.
!
! The extended type decides how the three parts form the full name.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/GetFileParts_test_1.F90)
!
! See also: [[obj_GetFilePath]], [[obj_GetFileName]],
! [[obj_GetFileExt]], [[obj_SetFilePath]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetFileParts(obj, path, fileName, ext)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    TYPE(String), INTENT(OUT) :: path
    !! path of the file
    TYPE(String), INTENT(OUT) :: fileName
    !! name of the file without extension
    TYPE(String), INTENT(OUT) :: ext
    !! extension of the file, including the dot
  END SUBROUTINE obj_GetFileParts
END INTERFACE

!----------------------------------------------------------------------------
!                                                     IsOpen@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns true if the file is open
!
! Returns true if the file is open, and false otherwise.
! The extended types update this status in `Open`, `Close`, and
! `Delete`, with [[obj_SetOpenStat]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Returns:
!   ans : LOGICAL(LGT) - true if the file is open
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/IsOpen_test_1.F90)
!   checks the status after Open, Close, and Delete
!
! See also: [[obj_SetOpenStat]], [[obj_Open]], [[obj_Close]],
! [[obj_Delete]]

INTERFACE
  MODULE FUNCTION obj_IsOpen(obj) RESULT(ans)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    LOGICAL(LGT) :: ans
    !! true if the file is open
  END FUNCTION obj_IsOpen
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsEOF@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns true at the end of the file
!
! Returns the end of file status of `obj`.
! You change the status with [[obj_SetEOFStat]].
! It is false for a new file.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Returns:
!   ans : LOGICAL(LGT) - true at the end of the file
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/SetEOFStat_test_1.F90)
!   sets the status, then reads it with `IsEOF`
!
! See also: [[obj_SetEOFStat]]

INTERFACE
  MODULE FUNCTION obj_IsEOF(obj) RESULT(ans)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    LOGICAL(LGT) :: ans
    !! true at the end of the file
  END FUNCTION obj_IsEOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                     IsRead@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns true if the file has read access
!
! Returns true if the file has read access, and false otherwise.
! You change the status with [[obj_SetReadStat]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Returns:
!   ans : LOGICAL(LGT) - true if the file has read access
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/IsRead_test_1.F90)
!   checks `IsRead` and `IsWrite` for two access modes
!
! See also: [[obj_IsWrite]], [[obj_SetReadStat]]

INTERFACE
  MODULE FUNCTION obj_IsRead(obj) RESULT(ans)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    LOGICAL(LGT) :: ans
    !! true if the file has read access
  END FUNCTION obj_IsRead
END INTERFACE

!----------------------------------------------------------------------------
!                                                    IsWrite@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Returns true if the file has write access
!
! Returns true if the file has write access, and false otherwise.
! You change the status with [[obj_SetWriteStat]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Returns:
!   ans : LOGICAL(LGT) - true if the file has write access
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/IsRead_test_1.F90)
!   checks `IsRead` and `IsWrite` for two access modes
!
! See also: [[obj_IsRead]], [[obj_SetWriteStat]]

INTERFACE
  MODULE FUNCTION obj_IsWrite(obj) RESULT(ans)
    CLASS(AbstractFile_), INTENT(IN) :: obj
    !! file
    LOGICAL(LGT) :: ans
    !! true if the file has write access
  END FUNCTION obj_IsWrite
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Open@Deferred
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Open the file (deferred)
!
! Abstract interface of the deferred binding `Open`.
! The extended types must provide it. It opens the file and sets the
! open status to true with [[obj_SetOpenStat]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/IsOpen_test_1.F90)
!   opens a `FortranFile_` and checks the status
!
! See also: [[obj_IsOpen]], [[obj_Close]], [[obj_Delete]]

ABSTRACT INTERFACE
  SUBROUTINE obj_Open(obj)
    IMPORT :: AbstractFile_
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
  END SUBROUTINE obj_Open
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Close@Deferred
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Close the file (deferred)
!
! Abstract interface of the deferred binding `Close`.
! The extended types must provide it. It closes the file and sets the
! open status to false with [[obj_SetOpenStat]].
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/IsOpen_test_1.F90)
!   closes a `FortranFile_` and checks the status
!
! See also: [[obj_IsOpen]], [[obj_Open]], [[obj_Delete]]

ABSTRACT INTERFACE
  SUBROUTINE obj_Close(obj)
    IMPORT :: AbstractFile_
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
  END SUBROUTINE obj_Close
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Delete@Deferred
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Delete the file (deferred)
!
! Abstract interface of the deferred binding `Delete`.
! The extended types must provide it. It deletes the file from the disk.
! The exact rules, for example whether the file must be open, depend
! on the extended type.
!
! Changes:
!   - 2026-10-27: renamed the procedures to the `obj_` prefix
!
! Examples
!
! - [test 1](|classes|AbstractFile/examples/IsOpen_test_1.F90)
!   opens a `FortranFile_`, deletes it, and checks the status
!
! See also: [[obj_IsOpen]], [[obj_Open]], [[obj_Close]]

ABSTRACT INTERFACE
  SUBROUTINE obj_Delete(obj)
    IMPORT :: AbstractFile_
    CLASS(AbstractFile_), INTENT(INOUT) :: obj
    !! file
  END SUBROUTINE obj_Delete
END INTERFACE

END MODULE AbstractFile_Class
