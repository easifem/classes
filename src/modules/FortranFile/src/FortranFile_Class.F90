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
! summary: Defines `FortranFile_`, a wrapper of native Fortran files
!
! This module defines the class `FortranFile_`.
! It extends `AbstractFile_`.
! It gives a simple interface to the native Fortran file features.
! It also checks for errors.
!
! The class has no methods to read or write data.
! Child classes, such as `TxtFile_`, add them.
!
! The design follows `FileType_Fortran.F90` of the Futility package.
! The original source is at
! https://github.com/CASL/Futility/blob/master/src/AbstractFile_.F90.
! The easifem library adapted the code to its own code standard.

MODULE FortranFile_Class
USE AbstractFile_Class, ONLY: AbstractFile_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: fileopt => TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

PUBLIC :: FortranFile_
PUBLIC :: FortranFilePointer_
PUBLIC :: FortranFileInitiate
PUBLIC :: FortranFileDeallocate
PUBLIC :: FortranFileBackspace
PUBLIC :: FortranFileRewind

!----------------------------------------------------------------------------
!                                                               FortranFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-07
! summary: Datatype for handling fortran files
!
! `FortranFile_` extends `AbstractFile_`.
! It gives a simple interface to the native Fortran file features.
! It also checks for errors.
!
! It has no methods to read or write data.
! The data can be in ASCII or binary format.
! Child classes, such as `TxtFile_`, add the methods for each format.
!
! Most components are private.
! Use the `Is*` and `Get*` methods to read them.
! The components `comment`, `separator` and `delimiter` are public.

TYPE, EXTENDS(AbstractFile_) :: FortranFile_
  PRIVATE
  LOGICAL(LGT) :: initstat = .FALSE.
  !! true after `Initiate`
  INTEGER(I4B) :: unitno = -1
  !! unit number, -1 if not set
  INTEGER(I4B) :: reclval = -1
  !! record length for direct access, -1 if not set
  LOGICAL(LGT) :: formatstat = .FALSE.
  !! true for a `FORMATTED` file
  CHARACTER(10) :: accessopt = fileopt%sequential
  !! access option: `SEQUENTIAL`, `DIRECT` or `STREAM`
  LOGICAL(LGT) :: newstat = .FALSE.
  !! true if the status is not `"OLD"`
  LOGICAL(LGT) :: overwrite = .FALSE.
  !! true if `Open` may overwrite an existing file
  LOGICAL(LGT) :: scratchstat = .FALSE.
  !! true if the status is `"SCRATCH"`
  LOGICAL(LGT) :: padstat = .FALSE.
  !! true if the file pads records
  LOGICAL(LGT) :: getNewUnit = .FALSE.
  !! true if `Open` asks the compiler for a free unit number
  CHARACTER(6) :: posopt = 'ASIS  '
  !! position option: `REWIND`, `APPEND` or `ASIS`
  CHARACTER(1), PUBLIC :: comment = fileopt%hash
  !! comment character, default `#`
  CHARACTER(1), PUBLIC :: separator = fileopt%space
  !! separator character, default a space
  CHARACTER(2), PUBLIC :: delimiter = fileopt%lf
  !! line delimiter, default a line feed

CONTAINS
  PRIVATE

  !! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(Obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => obj_Deallocate
  FINAL :: obj_final
  PROCEDURE, PUBLIC, PASS(Obj) :: OPEN => obj_Open
  PROCEDURE, PUBLIC, PASS(Obj) :: CLOSE => obj_Close
  PROCEDURE, PUBLIC, PASS(Obj) :: Delete => obj_Delete
  PROCEDURE, PUBLIC, PASS(Obj) :: BACKSPACE => obj_Backspace
  PROCEDURE, PUBLIC, PASS(Obj) :: REWIND => obj_Rewind

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(Obj) :: SetStatus => obj_SetStatus

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(Obj) :: GetUnitNo => obj_GetUnitNo
  PROCEDURE, PUBLIC, PASS(Obj) :: GetRecLen => obj_GetRecLen

  ! @EnquireMethods
  PROCEDURE, PUBLIC, PASS(Obj) :: IsFormatted => obj_IsFormatted
  PROCEDURE, PUBLIC, PASS(Obj) :: IsDirect => obj_IsDirect
  PROCEDURE, PUBLIC, PASS(Obj) :: IsPadded => obj_IsPadded
  PROCEDURE, PUBLIC, PASS(Obj) :: IsNew => obj_IsNew
  PROCEDURE, PUBLIC, PASS(Obj) :: IsOverwrite => obj_IsOverwrite
  PROCEDURE, PUBLIC, PASS(Obj) :: IsInitiated => obj_IsInitiated
END TYPE FortranFile_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

TYPE(FortranFile_), PUBLIC, PARAMETER :: TypeFortranFile = FortranFile_()

!----------------------------------------------------------------------------
!                                                        FortranFilePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a [[FortranFile_]]
!
! Use it to build arrays of pointers to fortran files.

TYPE :: FortranFilePointer_
  CLASS(FortranFile_), POINTER :: ptr => NULL()
  !! pointer to the file object
END TYPE FortranFilePointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Initiates the fortran file object
!
! Stores the file name and the open options in `obj`.
! It does not open the file. Call `Open` for that.
!
! The method splits `filename` into path, name and extension.
! If the path is empty, it uses the current directory `./`.
!
! It also creates the directory of the file.
! It skips this step if `status` is `"OLD"` or `"SCRATCH"`.
! See [[FortranFile_:SetStatus]] for the meaning of each status.
!
! If `unit` is absent, `Open` asks the compiler for a free unit number.
!
! @note
! `recl` must be greater than 0 when `access` is `"DIRECT"`.
! @endnote
!
! @note
! If `obj` already holds an initiated file, call `Deallocate` first.
! @endnote
!
! Changes:
!   - 2026-12-15: Stream access no longer needs `recl`
!   - 2026-12-15: Status `"SCRATCH"` creates no directory
!
! Examples
!
! - [test 1](|classes|FortranFile/examples/Initiate_test_1.F90)
!
! See also: [[FortranFile_:Open]], [[FortranFile_:Deallocate]]

INTERFACE FortranFileInitiate
  MODULE SUBROUTINE obj_Initiate( &
    obj, filename, unit, status, access, FORM, position, action, pad, &
    recl, comment, separator, delimiter)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the file, with an optional path and extension
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
    !! unit number
    !! It must not be `stdout`, `stdin` or `stderr`.
    !! It must not be in use.
    !! Default is a free unit chosen by the compiler
    CHARACTER(*), OPTIONAL, INTENT(IN) :: status
    !! OLD, NEW, SCRATCH, REPLACE, UNKNOWN
    !! UNKNOWN behaves like REPLACE
    !! SCRATCH ignores `filename`
    !! Default is REPLACE
    CHARACTER(*), OPTIONAL, INTENT(IN) :: access
    !! DIRECT, SEQUENTIAL, STREAM
    !! Default is SEQUENTIAL
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! FORMATTED, UNFORMATTED
    !! Default: `FORMATTED`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: position
    !! REWIND, APPEND, ASIS
    !! Default is ASIS
    CHARACTER(*), OPTIONAL, INTENT(IN) :: action
    !! READ, WRITE, READWRITE
    !! Default is READWRITE
    CHARACTER(*), OPTIONAL, INTENT(IN) :: pad
    !! YES, NO
    !! Default is YES
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: recl
    !! record length, used for direct access
    !! Default is the value already in `obj`, which is -1
    CHARACTER(*), OPTIONAL, INTENT(IN) :: comment
    !! comment character
    !! Default is `#`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: separator
    !! separator character
    !! Default is a space
    CHARACTER(*), OPTIONAL, INTENT(IN) :: delimiter
    !! line delimiter
    !! Default is a line feed
  END SUBROUTINE obj_Initiate
END INTERFACE FortranFileInitiate

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Resets the fortran file object to its default state
!
! Closes the file if it is open, then resets all components of `obj`.
! After this call, you can call `Initiate` on `obj` again.
!
! If `delete` is true, the method also deletes the file.
! The file can be open or closed.
!
! Changes:
!   - 2026-12-15: `delete` also works for a file that is not open
!   - 2026-12-15: Resets `delimiter` to a line feed
!
! Examples
!
! - [test 1](|classes|FortranFile/examples/Deallocate_test_1.F90)
!
! See also: [[FortranFile_:Initiate]], [[FortranFile_:Close]],
! [[FortranFile_:Delete]]

INTERFACE FortranFileDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj, delete)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: delete
    !! if true, deletes the file from the disk
    !! Default is false
  END SUBROUTINE obj_Deallocate
END INTERFACE FortranFileDeallocate

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Finalizer of the fortran file object
!
! The compiler calls this routine when it destroys `obj`.
! It calls `Deallocate` without deleting the file.
!
! See also: [[FortranFile_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Open@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Opens the fortran file
!
! Opens the file with the options given to `Initiate`.
! It does nothing if `obj` is not initiated or the file is already open.
!
! The status decides how the call treats the file.
!
! 1. `"OLD"`: the file must exist.
! 2. `"NEW"`: the file must not exist. The call creates it.
! 3. `"REPLACE"` or `"UNKNOWN"`: the call creates the file or replaces
!    the existing one.
! 4. `"SCRATCH"`: the call opens a temporary file without a name.
!
! @note
! With status `"NEW"`, you can open the file only once. To open it again
! after `Close`, first call `SetStatus` with `"OLD"`.
! @endnote
!
! For direct access, it also passes the record length.
!
! Changes:
!   - 2026-12-15: Stream files open with stream access, not direct access
!   - 2026-12-15: `"NEW"` fails on an existing file
!   - 2026-12-15: `"SCRATCH"` opens a scratch file
!
! Examples
!
! - [test 1](|classes|FortranFile/examples/Open_test_1.F90)
! - [test 2](|classes|FortranFile/examples/Open_test_2.F90)
!   with stream access
! - [test 3](|classes|FortranFile/examples/Open_test_3.F90)
!   with status `NEW` and `SCRATCH`
!
! See also: [[FortranFile_:Initiate]], [[FortranFile_:Close]],
! [[FortranFile_:SetStatus]]

INTERFACE
  MODULE SUBROUTINE obj_Open(obj)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object, after `Initiate`
  END SUBROUTINE obj_Open
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Close@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Closes the fortran file
!
! Closes the file and keeps it on the disk.
! A scratch file disappears when you close it.
! It does nothing if `obj` is not initiated or the file is not open.
!
! See also: [[FortranFile_:Open]], [[FortranFile_:Delete]]

INTERFACE
  MODULE SUBROUTINE obj_Close(obj)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
  END SUBROUTINE obj_Close
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Delete@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Closes the fortran file and deletes it from the disk
!
! It also deletes a file that is not open.
! It does nothing if `obj` is not initiated or the file does not exist.
! It also does nothing for a closed scratch file.
!
! Changes:
!   - 2026-12-15: Deletes a file that is not open
!
! Examples
!
! - [test 1](|classes|FortranFile/examples/Delete_test_1.F90)
!
! See also: [[FortranFile_:Close]], [[FortranFile_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Delete(obj)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
  END SUBROUTINE obj_Delete
END INTERFACE

!----------------------------------------------------------------------------
!                                               Backspace@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Moves the file position back by one record
!
! For a text file, one record is one line.
! It also clears the end-of-file flag.
! It does nothing if `obj` is not initiated or the file is not open.
!
! Examples
!
! - [test 1](|classes|FortranFile/examples/Backspace_test_1.F90)
!
! See also: [[FortranFile_:Rewind]]

INTERFACE FortranFileBackspace
  MODULE SUBROUTINE obj_Backspace(obj)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
  END SUBROUTINE obj_Backspace
END INTERFACE FortranFileBackspace

!----------------------------------------------------------------------------
!                                                  Rewind@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Moves the file position to the beginning of the file
!
! The file stays open and keeps its content.
! It also clears the end-of-file flag.
! It does nothing if `obj` is not initiated or the file is not open.
!
! Changes:
!   - 2026-12-15: `macOS` no longer closes and reopens the file
!
! Examples
!
! - [test 1](|classes|FortranFile/examples/Rewind_test_1.F90)
! - [test 2](|classes|FortranFile/examples/Rewind_test_2.F90)
!   with position `APPEND`
!
! See also: [[FortranFile_:Backspace]]

INTERFACE FortranFileRewind
  MODULE SUBROUTINE obj_Rewind(obj)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
  END SUBROUTINE obj_Rewind
END INTERFACE FortranFileRewind

!----------------------------------------------------------------------------
!                                                       SetStatus@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Sets the status of the file
!
! The status decides how `Open` treats the file.
!
! 1. `"OLD"`: the file exists already. It is not overwritten.
! 2. `"NEW"`: `Open` creates the file. It fails if the file exists.
! 3. `"REPLACE"` or `"UNKNOWN"`: `Open` creates the file and overwrites
!    an existing one.
! 4. `"SCRATCH"`: `Open` creates a temporary file. It ignores the file
!    name. The file disappears on `Close`.
!
! The text of `status` is not case sensitive.
!
! Changes:
!   - 2026-12-15: `"NEW"` no longer overwrites an existing file
!   - 2026-12-15: `"SCRATCH"` gives a temporary file
!
! Examples
!
! - [test 1](|classes|FortranFile/examples/SetStatus_test_1.F90)
!
! See also: [[FortranFile_:Initiate]], [[FortranFile_:Open]]

INTERFACE
  MODULE SUBROUTINE obj_SetStatus(obj, status)
    CLASS(FortranFile_), INTENT(INOUT) :: obj
    !! the file object
    CHARACTER(*), INTENT(IN) :: status
    !! OLD, NEW, SCRATCH, REPLACE, UNKNOWN
    LOGICAL(LGT) :: ans
  END SUBROUTINE obj_SetStatus
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetUnitNo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns the unit number of the fortran file
!
! The unit number is -1 until `Open` opens the file.
! It also stays set if you pass `unit` to `Initiate`.
!
! Returns:
!   ans : INTEGER(I4B) - unit number of the file
!
! See also: [[FortranFile_:Initiate]], [[FortranFile_:Open]]

INTERFACE
  MODULE PURE FUNCTION obj_GetUnitNo(obj) RESULT(ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    INTEGER(I4B) :: ans
    !! unit number of the file
  END FUNCTION obj_GetUnitNo
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetRecLen@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns the record length of the fortran file
!
! Direct access files need a record length. Other files ignore it.
! The value is -1 if `Initiate` received no `recl`.
!
! Returns:
!   ans : INTEGER(I4B) - record length
!
! See also: [[FortranFile_:Initiate]], [[FortranFile_:IsDirect]]

INTERFACE
  MODULE PURE FUNCTION obj_GetRecLen(obj) RESULT(ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    INTEGER(I4B) :: ans
    !! record length, -1 if not set
  END FUNCTION obj_GetRecLen
END INTERFACE

!----------------------------------------------------------------------------
!                                                 IsFormatted@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns true if the file has the form `FORMATTED`
!
! The form comes from the `FORM` argument of `Initiate`.
!
! Returns:
!   ans : LOGICAL(LGT) - true for `FORMATTED`, false for `UNFORMATTED`
!
! See also: [[FortranFile_:Initiate]]

INTERFACE
  MODULE PURE FUNCTION obj_IsFormatted(obj) RESULT(ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    LOGICAL(LGT) :: ans
    !! true for a `FORMATTED` file
  END FUNCTION obj_IsFormatted
END INTERFACE

!----------------------------------------------------------------------------
!                                                    IsDirect@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns true if the file uses direct access
!
! The access mode comes from the `access` argument of `Initiate`.
! The method returns false for sequential and stream access.
!
! Changes:
!   - 2026-12-15: Returns false for stream access
!
! Returns:
!   ans : LOGICAL(LGT) - true for `DIRECT`, false otherwise
!
! Examples
!
! - [test 2 of Open](|classes|FortranFile/examples/Open_test_2.F90)
!
! See also: [[FortranFile_:Initiate]], [[FortranFile_:GetRecLen]]

INTERFACE
  MODULE PURE FUNCTION obj_IsDirect(obj) RESULT(ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    LOGICAL(LGT) :: ans
    !! true for direct access
  END FUNCTION obj_IsDirect
END INTERFACE

!----------------------------------------------------------------------------
!                                                    IsPadded@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns true if the file pads records
!
! The padding option comes from the `pad` argument of `Initiate`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `pad` is `"YES"`
!
! See also: [[FortranFile_:Initiate]]

INTERFACE
  MODULE PURE FUNCTION obj_IsPadded(obj) RESULT(ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    LOGICAL(LGT) :: ans
    !! true if the file pads records
  END FUNCTION obj_IsPadded
END INTERFACE

!----------------------------------------------------------------------------
!                                                       IsNew@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns true if the file has the status of a new file
!
! The status is false for `"OLD"`.
! It is true for `"NEW"`, `"SCRATCH"`, `"REPLACE"` and `"UNKNOWN"`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the status is not `"OLD"`
!
! See also: [[FortranFile_:SetStatus]], [[FortranFile_:IsOverwrite]]

INTERFACE
  MODULE PURE FUNCTION obj_IsNew(obj) RESULT(Ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    LOGICAL(LGT) :: ans
    !! true if the file has a new status
  END FUNCTION obj_IsNew
END INTERFACE

!----------------------------------------------------------------------------
!                                                 IsOverwrite@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns true if `Open` may overwrite an existing file
!
! The value is false for `"OLD"` and `"NEW"`.
! It is true for `"REPLACE"`, `"UNKNOWN"` and `"SCRATCH"`.
!
! Changes:
!   - 2026-12-15: Returns false for `"NEW"`
!
! Returns:
!   ans : LOGICAL(LGT) - false if the status is `"OLD"` or `"NEW"`
!
! See also: [[FortranFile_:SetStatus]], [[FortranFile_:IsNew]]

INTERFACE
  MODULE PURE FUNCTION obj_IsOverwrite(obj) RESULT(Ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    LOGICAL(LGT) :: ans
    !! true if an existing file may be overwritten
  END FUNCTION obj_IsOverwrite
END INTERFACE

!----------------------------------------------------------------------------
!                                                IsInitiated@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-19
! summary: Returns true if `Initiate` has been called on the file
!
! `Deallocate` sets the value back to false.
!
! Returns:
!   ans : LOGICAL(LGT) - true after `Initiate`
!
! See also: [[FortranFile_:Initiate]], [[FortranFile_:Deallocate]]

INTERFACE
  MODULE PURE FUNCTION obj_IsInitiated(obj) RESULT(Ans)
    CLASS(FortranFile_), INTENT(IN) :: obj
    !! the file object
    LOGICAL(LGT) :: ans
    !! true after `Initiate`
  END FUNCTION obj_IsInitiated
END INTERFACE

END MODULE FortranFile_Class
