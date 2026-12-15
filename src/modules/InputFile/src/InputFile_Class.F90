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
! summary: Defines `InputFile_`, a formatted text file for reading lines.
!
! This module defines the type `InputFile_`. It extends `FortranFile_`.
! An `InputFile_` object opens an existing text file for reading.
!
! The object reads the file one line at a time.
! It remembers the first character of the last line read.
! It can also copy each line it reads to another unit.
! This copy is the echo.
!
! The module also defines the constant `TypeInputFile` and the pointer
! wrapper `InputFilePointer_`.

MODULE InputFile_Class
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                                 InputFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: A formatted text file that is read line by line.
!
! `InputFile_` extends `FortranFile_`. It opens an existing file for
! reading with `Initiate`. `ReadLine` then returns the lines one by one.
!
! The object stores the first character of the last two lines read.
! It can echo each line it reads to a second unit.
!
! Examples
!
! - [test 1](|classes|InputFile/examples/Initiate_test_1.F90)
!   opens a file
! - [test 2](|classes|InputFile/examples/ReadLine_test_1.F90)
!   reads lines
!
! See also: [[InputFile_:Initiate]], [[InputFile_:ReadLine]]

TYPE, EXTENDS(FortranFile_) :: InputFile_
  PRIVATE
  LOGICAL(LGT) :: echostat = .FALSE.
    !! If `.TRUE.`, `ReadLine` writes each line to `echounit`.
  INTEGER(I4B) :: echounit = -1
    !! Unit that receives the echoed lines. `-1` means no unit yet.
  CHARACTER(LEN=1) :: probe = ''
    !! First character of the line read last
  CHARACTER(LEN=1) :: lastprobe = ''
    !! First character of the line read before the last one
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
    !! Opens the file for reading
  PROCEDURE, PUBLIC, PASS(obj) :: REWIND => obj_Rewind
    !! Moves the file back to its first line
  PROCEDURE, PUBLIC, PASS(obj) :: BACKSPACE => obj_Backspace
    !! Moves the file back by one line
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
    !! Closes the file and resets the object
  PROCEDURE, PUBLIC, PASS(obj) :: Clear => obj_Deallocate
    !! Same as `Deallocate`
  PROCEDURE, PUBLIC, PASS(obj) :: ReadLine => obj_ReadLine
    !! Reads the next line into a string
  PROCEDURE, PUBLIC, PASS(obj) :: SetEchoStat => obj_SetEchoStat
    !! Switches the echo on or off
  PROCEDURE, PUBLIC, PASS(obj) :: GetEchoStat => obj_GetEchoStat
    !! Returns the echo status
  PROCEDURE, PUBLIC, PASS(obj) :: SetEchoUnit => obj_SetEchoUnit
    !! Sets the unit that receives the echoed lines
  PROCEDURE, PUBLIC, PASS(obj) :: GetEchoUnit => obj_GetEchoUnit
    !! Returns the unit that receives the echoed lines
  PROCEDURE, PUBLIC, PASS(obj) :: GetProbe => obj_GetProbe
    !! Returns the first character of the line read last
END TYPE InputFile_

PUBLIC :: InputFile_

!----------------------------------------------------------------------------
!                                                              TypeInputFile
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant of type `InputFile_` with default components.
!
! `TypeInputFile` holds the default value of an `InputFile_` object.
! It has no open file. Echo is off and the echo unit is `-1`.

TYPE(InputFile_), PUBLIC, PARAMETER :: TypeInputFile = InputFile_()

!----------------------------------------------------------------------------
!                                                           InputFilePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to an `InputFile_` object.
!
! Use it to build arrays of pointers to input files.

TYPE :: InputFilePointer_
  CLASS(InputFile_), POINTER :: ptr => NULL()
    !! pointer to an input file; null by default
END TYPE InputFilePointer_

PUBLIC :: InputFilePointer_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-05-02
! summary: Opens a text file for reading.
!
! Opens the file `filename` as a formatted, sequential file for reading.
! The file must exist. The routine places the read position at its start.
!
! The routine always uses `status="OLD"`, `access="SEQUENTIAL"`,
! `form="FORMATTED"`, `action="READ"` and `position="REWIND"`.
!
! The object stores `comment`, `separator` and `delimiter`.
! If one is absent, the object keeps the value it has.
! `ReadLine` does not use them.
!
! @note
! The routine accepts `status`, `access`, `form`, `position`, `action`,
! `pad` and `recl` for compatibility. It ignores them.
! @endnote
!
! Changes:
!   - 2026-12-15: stores `comment`, `separator` and `delimiter`
!
! Examples
!
! - [test 1](|classes|InputFile/examples/Initiate_test_1.F90)
! - [test 2](|classes|InputFile/examples/Initiate_test_2.F90)
!   sets the comment, separator and delimiter
!
! See also: [[InputFile_:Clear]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, filename, unit, status, access, form, position, action, pad, &
    recl, comment, separator, delimiter)
    CLASS(InputFile_), INTENT(INOUT) :: obj
    !! input file object
    CHARACTER(LEN=*), INTENT(IN) :: filename
    !! path of the file to open
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
    !! unit number to use for the file
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: status
    !! ignored
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: access
    !! ignored
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: form
    !! ignored
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: position
    !! ignored
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: action
    !! ignored
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: pad
    !! ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: recl
    !! ignored
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: comment
    !! comment character
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: separator
    !! separator character
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: delimiter
    !! line delimiter
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Rewind
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Moves the file back to its first line.
!
! Rewinds the file to its start.
! It also clears the stored first characters of the last two lines read.
! After this call, `GetProbe` returns a blank.
!
! Examples
!
! - [test 1](|classes|InputFile/examples/Rewind_test_1.F90)
!
! See also: [[InputFile_:Backspace]], [[InputFile_:GetProbe]]

INTERFACE
  MODULE SUBROUTINE obj_Rewind(obj)
    CLASS(InputFile_), INTENT(INOUT) :: obj
    !! input file object
  END SUBROUTINE obj_Rewind
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Backspace
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Moves the file back by one line.
!
! Steps back over the line read last.
! The next `ReadLine` reads that line again.
! `GetProbe` then returns the first character of the line before it.
!
! @note
! The object keeps a single earlier probe character.
! After two calls in a row, `GetProbe` returns a blank.
! @endnote
!
! Changes:
!   - 2026-12-15: a second call in a row clears the probe
!
! Examples
!
! - [test 1](|classes|InputFile/examples/Backspace_test_1.F90)
! - [test 2](|classes|InputFile/examples/Backspace_test_2.F90)
!   moves back by two lines
!
! See also: [[InputFile_:Rewind]], [[InputFile_:ReadLine]]

INTERFACE
  MODULE SUBROUTINE obj_Backspace(obj)
    CLASS(InputFile_), INTENT(INOUT) :: obj
    !! input file object
  END SUBROUTINE obj_Backspace
END INTERFACE

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Closes the file and resets the object.
!
! Closes the file and resets the object to its initial state.
! The routine switches the echo off, sets the echo unit to `-1` and
! clears the stored probe characters.
!
! If `delete` is `.TRUE.`, the routine deletes the file when it closes it.
! The default is `.FALSE.`.
!
! `Deallocate` and `Clear` are two names of this routine.
!
! Changes:
!   - 2026-12-15: `Deallocate` also calls this routine
!
! Examples
!
! - [test 1](|classes|InputFile/examples/Clear_test_1.F90)
! - [test 2](|classes|InputFile/examples/Deallocate_test_1.F90)
!   resets the object with `Deallocate`
!
! See also: [[InputFile_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj, delete)
    CLASS(InputFile_), INTENT(INOUT) :: obj
    !! input file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: delete
    !! if `.TRUE.`, delete the file on close; default `.FALSE.`
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 ReadLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reads the next line of the file into a string.
!
! Reads one full line, whatever its length, and returns it in `line`.
! The line has no trailing blanks.
!
! The routine also stores the first character of the line.
! `GetProbe` returns it.
!
! If echo is on, the routine writes the line to the echo unit.
! It skips the echo until you set an echo unit.
! See [[InputFile_:SetEchoStat]] and [[InputFile_:SetEchoUnit]].
!
! If the file is not open or has reached its end, `line` is empty.
! At the end of the file, the routine sets the end-of-file status.
!
! If the read fails, the routine stops reading.
! Then `line` is empty and `GetProbe` returns a blank.
!
! In debug builds, the routine raises an error if the read or the echo
! fails. Release builds raise no error.
!
! Changes:
!   - 2026-12-15: a read error no longer causes an endless loop
!   - 2026-12-15: skips the echo if there is no echo unit
!   - 2026-12-15: raises no error in release builds
!
! Examples
!
! - [test 1](|classes|InputFile/examples/ReadLine_test_1.F90)
! - [test 2](|classes|InputFile/examples/ReadLine_test_2.F90)
!   handles a read error
! - [test 3](|classes|InputFile/examples/ReadLine_test_3.F90)
!   reads long lines that end with blanks
!
! See also: [[InputFile_:GetProbe]], [[InputFile_:Backspace]]

INTERFACE
  MODULE SUBROUTINE obj_ReadLine(obj, line)
    CLASS(InputFile_), INTENT(INOUT) :: obj
    !! input file object
    TYPE(String), INTENT(OUT) :: line
    !! the line read
  END SUBROUTINE obj_ReadLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                               SetEchoStat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Switches the echo of lines read on or off.
!
! If `bool` is `.TRUE.`, `ReadLine` writes each line it reads to the
! echo unit. If `bool` is `.FALSE.`, it does not.
!
! Set the echo unit with `SetEchoUnit`.
! `ReadLine` echoes nothing until you set it.
!
! Changes:
!   - 2026-12-15: echo without an echo unit does nothing
!
! Examples
!
! - [test 1](|classes|InputFile/examples/SetEchoStat_test_1.F90)
! - [test 2](|classes|InputFile/examples/SetEchoStat_test_2.F90)
!   switches the echo on without an echo unit
!
! See also: [[InputFile_:GetEchoStat]], [[InputFile_:SetEchoUnit]]

INTERFACE
  MODULE SUBROUTINE obj_SetEchoStat(obj, bool)
    CLASS(InputFile_), INTENT(INOUT) :: obj
    !! input file object
    LOGICAL(LGT), INTENT(IN) :: bool
    !! `.TRUE.` switches the echo on
  END SUBROUTINE obj_SetEchoStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetEchoStat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the echo status.
!
! Returns `.TRUE.` if `ReadLine` echoes the lines it reads.
! The default is `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - the echo status
!
! Examples
!
! - [test 1](|classes|InputFile/examples/GetEchoStat_test_1.F90)
!
! See also: [[InputFile_:SetEchoStat]]

INTERFACE
  MODULE PURE FUNCTION obj_GetEchoStat(obj) RESULT(ans)
    CLASS(InputFile_), INTENT(IN) :: obj
    !! input file object
    LOGICAL(LGT) :: ans
    !! echo status
  END FUNCTION obj_GetEchoStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                               SetEchoUnit
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the unit number that receives the echoed lines.
!
! Sets the unit to which `ReadLine` writes lines when echo is on.
!
! The routine accepts two kinds of unit numbers:
!
! - a number greater than zero, except `stdin`, `stdout` and `stderr`,
! - a negative number from `OPEN(NEWUNIT=...)`, while the unit is open.
!
! In debug builds, the routine raises an error for any other number and
! leaves the echo unit unchanged.
! Release builds do not check the number.
!
! Changes:
!   - 2026-12-15: accepts open `NEWUNIT` units and refuses `stdin`
!   - 2026-12-15: does not check the number in release builds
!
! Examples
!
! - [test 1](|classes|InputFile/examples/SetEchoUnit_test_1.F90)
! - [test 2](|classes|InputFile/examples/SetEchoUnit_test_2.F90)
!   echoes to a `NEWUNIT` unit
!
! See also: [[InputFile_:GetEchoUnit]], [[InputFile_:SetEchoStat]]

INTERFACE
  MODULE SUBROUTINE obj_SetEchoUnit(obj, unitno)
    CLASS(InputFile_), INTENT(INOUT) :: obj
    !! input file object
    INTEGER(I4B), INTENT(IN) :: unitno
    !! echo unit number, not `stdin`, `stdout` or `stderr`
  END SUBROUTINE obj_SetEchoUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetEchoUnit
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the unit number that receives the echoed lines.
!
! Returns the echo unit number.
! The value is `-1` until you set an echo unit.
!
! Returns:
!   ans : INTEGER(I4B) - the echo unit number
!
! Examples
!
! - [test 1](|classes|InputFile/examples/GetEchoUnit_test_1.F90)
!
! See also: [[InputFile_:SetEchoUnit]]

INTERFACE
  MODULE PURE FUNCTION obj_GetEchoUnit(obj) RESULT(ans)
    CLASS(InputFile_), INTENT(IN) :: obj
    !! input file object
    INTEGER(I4B) :: ans
    !! echo unit number
  END FUNCTION obj_GetEchoUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 GetProbe
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the first character of the line read last.
!
! Returns the first character of the line that `ReadLine` read last.
! It returns a blank if the line was empty or starts with a blank.
! It also returns a blank after `Rewind` or `Clear`.
!
! Use it to test whether a line is, for example, a comment.
!
! Returns:
!   ans : CHARACTER(LEN=1) - first character of the last line read
!
! Examples
!
! - [test 1](|classes|InputFile/examples/GetProbe_test_1.F90)
!
! See also: [[InputFile_:ReadLine]]

INTERFACE
  MODULE PURE FUNCTION obj_GetProbe(obj) RESULT(ans)
    CLASS(InputFile_), INTENT(IN) :: obj
    !! input file object
    CHARACTER(LEN=1) :: ans
    !! first character of the last line read
  END FUNCTION obj_GetProbe
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE InputFile_Class
