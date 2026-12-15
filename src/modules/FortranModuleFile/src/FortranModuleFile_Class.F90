! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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
! date: 2026-02-01
! status: stable
! extpkgs: none
! tags:
!   - file
!   - docs
! summary: Read EASIFEM Fortran module files and write markdown docs
!
! This module defines [[FortranModuleFile_]], which extends
! [[TxtFile_]]. The class reads the module source files of EASIFEM.
! It also creates markdown documentation from them.

MODULE FortranModuleFile_Class
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MarkdownData_Class, ONLY: MarkdownData_
USE ProcedureData_Class, ONLY: ProcedureData_
USE ProcedureData_Class, ONLY: ProcedureDataPointer_
USE ProcedureData_Class, ONLY: ProcedureEntry_
USE String_Class, ONLY: String
USE TxtFile_Class, ONLY: TxtFile_
USE UserTypeData_Class, ONLY: UserTypeData_
USE UserTypeData_Class, ONLY: UserTypeDataPointer_
USE UserTypeData_Class, ONLY: UserTypeEntry_
IMPLICIT NONE

PRIVATE
PUBLIC :: FortranModuleFile_

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "FortranModuleFile_Class()"
#endif

!----------------------------------------------------------------------------
!                                                         UserTypeEntryList_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The fields and methods of one user type
!
! `UserTypeData_` only points to its fields and methods.
! [[FortranModuleFile_]] owns them, and keeps them in this type so that
! it can free them.

TYPE :: UserTypeEntryList_
  TYPE(UserTypeEntry_), POINTER :: fields(:) => NULL()
  !! fields of the user type
  TYPE(UserTypeEntry_), POINTER :: methods(:) => NULL()
  !! methods of the user type
END TYPE UserTypeEntryList_

!----------------------------------------------------------------------------
!                                                         FortranModuleFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-01
! summary: This class contains data of a fortran module file
!
! `FortranModuleFile_` holds the data of one Fortran module source file.
! It extends [[TxtFile_]], so it reads the file line by line.
!
! The object owns the parsed user types and procedures.
! `Deallocate` frees them. It also runs when the object goes out of
! scope. Do not copy an object with `=`, because both copies would free
! the same data.
!
! The type has two groups of methods.
!
! 1. The reading methods parse the module name, the `USE` statements,
!    the user types and the procedure interfaces.
! 2. `GenerateMarkdownDocs` writes markdown documentation from the
!    parsed data.
!
! The parsed data is stored in the components listed below.

TYPE, EXTENDS(TxtFile_) :: FortranModuleFile_
  TYPE(String) :: moduleName
  !! name of the module
  TYPE(String) :: moduleDir
  !! directory where the markdown files of the module are created
  TYPE(MarkdownData_) :: md
  !! documentation of the module itself, in markdown format
  TYPE(String) :: moduleUsed
  !! the modules used by the module, separated by line feed characters
  TYPE(UserTypeDataPointer_), ALLOCATABLE :: userTypes(:)
  !! the user defined types of the module
  TYPE(ProcedureDataPointer_), ALLOCATABLE :: procs(:)
  !! the procedure interfaces of the module
  TYPE(UserTypeEntryList_), ALLOCATABLE, PRIVATE :: userTypeEntries(:)
  !! the fields and methods that `userTypes` points to

CONTAINS
  PRIVATE

  !@ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! free the parsed data and reset the file
  FINAL :: obj_Final
  !! finalizer, calls `Deallocate`

  !@ReadModuleFileMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ReadModuleFile => obj_ReadModuleFile
  !! parse the module source file
  PROCEDURE, PUBLIC, PASS(obj) :: ReadMarkdownData => obj_ReadMarkdownData
  !! parse the doc comment block that starts with `!>`
  PROCEDURE, PUBLIC, PASS(obj) :: SearchKeywordInCommentAtStart => &
    obj_SearchKeywordInCommentAtStart
  !! search for a keyword at the beginning of comments
  PROCEDURE, PUBLIC, PASS(obj) :: SearchKeywordInCommentAtStartBack => &
    obj_SearchKeywordInCommentAtStartBack
  !! search for a keyword at the beginning of comments in back mode
  PROCEDURE, PUBLIC, PASS(obj) :: SearchKeywordInSourceAtStart => &
    obj_SearchKeywordInSourceAtStart
  !! search for a keyword at the beginning of source code
  PROCEDURE, PUBLIC, PASS(obj) :: SearchUserTypes => obj_SearchUserTypes
  !! Search user types in the fortran source files
  PROCEDURE, PUBLIC, PASS(obj) :: SearchUserTypesBack => &
    obj_SearchUserTypesBack
  !! Search user types in the fortran source files in backward mode
  PROCEDURE, PUBLIC, PASS(obj) :: SearchProcedures => obj_SearchProcedures
  !! Search procedures in the fortran source files
  PROCEDURE, PUBLIC, PASS(obj) :: SearchProceduresBack => &
    obj_SearchProceduresBack
  !! Search procedures in the fortran source files in backward mode
  PROCEDURE, PUBLIC, PASS(obj) :: SkipBlankLinesBack => &
    obj_SkipBlankLinesBack
  !! Skip the blanklines and reach to a nonblank line in backward mode
  PROCEDURE, PUBLIC, PASS(obj) :: ReadModuleName => obj_ReadModuleName
  !! read the module name from the source file
  PROCEDURE, PUBLIC, PASS(obj) :: ReadModuleDir => obj_ReadModuleDir
  !! set `moduleDir` from `moduleName`
  PROCEDURE, PUBLIC, PASS(obj) :: ReadUseStatements => obj_ReadUseStatements
  !! read use statements in the module file
  PROCEDURE, PUBLIC, PASS(obj) :: ReadFortranLine => obj_ReadFortranLine
  !! Read a fortran line, check if line ends with &,
  !! if true read next line too
  PROCEDURE, PUBLIC, PASS(obj) :: ReadDocCommentLine => &
    obj_ReadDocCommentLine
  !! Read a doc comment, usually starts with !!,
  !! keep on appending the docs until a non docstring is found
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of fortran module file
  PROCEDURE, PUBLIC, PASS(obj) :: GenerateMarkdownDocs => &
    obj_GenerateMarkdownDocs
  !! Generate Markdown documentation for data stored in fortran module files

  !@UserTypesMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ReadUserTypes => obj_ReadUserTypes
  !! read user types from the module file
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalFieldsInUserType => &
    obj_GetTotalFieldsInUserType
  !! get total fields in the user types
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalMethodsInUserType => &
    obj_GetTotalMethodsInUserType
  !! get total Methods in user defined datatypes
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalUserTypes => obj_GetTotalUserTypes
  !! get total user types
  PROCEDURE, PUBLIC, PASS(obj) :: ReadFieldInUserType => &
    obj_ReadFieldInUserType
  !! Read a user type entry within the usertype block

  !@ProceduresMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ReadProcedures => obj_ReadProcedures
  !! read module procedures from the module file
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalArgsInProcedure => &
    obj_GetTotalArgsInProcedure
  !! get total number of arguments in a procedure
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalProcedures => &
    obj_GetTotalProcedures
  !! get total number of procedures in a module
  PROCEDURE, PUBLIC, PASS(obj) :: ReadArgInProcedure => &
    obj_ReadArgInProcedure
  !! Read an argument details in the procedure
END TYPE FortranModuleFile_

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Free the parsed data and reset the file
!
! Frees the user types and the procedures.
! It empties the module name, the module directory, the used modules and
! the markdown data.
! Then it resets the file like [[TxtFile_:Deallocate]].
!
! If `delete` is `.TRUE.`, the routine deletes the file on disk.
! Otherwise, it closes an open file.
!
! @note
! Pointers to the entries of `obj%userTypes` and `obj%procs` are not
! valid after this call.
! @endnote
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/Deallocate_test_1.F90)
!
! See also: [[FortranModuleFile_:ReadModuleFile]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj, delete)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: delete
    !! if `.TRUE.`, the file on disk is deleted; default `.FALSE.`
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Finalizer of `FortranModuleFile_`
!
! The compiler calls this routine when an object goes out of scope.
! It calls `Deallocate` without deleting the file.
!
! See also: [[FortranModuleFile_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                          DeallocateData@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Free the parsed data, but keep the file open
!
! Frees the user types and the procedures, and empties the strings and
! the markdown data. The file itself does not change.

INTERFACE
  MODULE SUBROUTINE obj_DeallocateData(obj)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
  END SUBROUTINE obj_DeallocateData
END INTERFACE

!----------------------------------------------------------------------------
!                                       DeallocateUserTypes@UserTypesMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Free the user types with their fields and methods

INTERFACE
  MODULE SUBROUTINE obj_DeallocateUserTypes(obj)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
  END SUBROUTINE obj_DeallocateUserTypes
END INTERFACE

!----------------------------------------------------------------------------
!                                     DeallocateProcedures@ProceduresMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Free the procedures with their arguments

INTERFACE
  MODULE SUBROUTINE obj_DeallocateProcedures(obj)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
  END SUBROUTINE obj_DeallocateProcedures
END INTERFACE

!----------------------------------------------------------------------------
!                                       ReadModuleFile@ReadModuleFileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-01
! summary: Parse the module source file
!
! Reads the whole module source file and fills `obj`.
! The file must be open with read access.
!
! The method reads these items in order.
!
! 1. The markdown data written in the `!>` comment before the module.
! 2. The module name, stored in `obj%moduleName`.
! 3. The module directory, stored in `obj%moduleDir`.
! 4. The `USE` statements.
! 5. The user defined types.
! 6. The procedures.
!
! The method first frees the data of an earlier read and rewinds the
! file. So the read starts at the first line of the file.
! You can call the method again on the same object.
!
! Changes:
!
! - 2026-12-15: can be called again; rewinds the file (issue #781).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadModuleFile_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/ReadModuleFile_test_2.F90)
!
! See also: [[FortranModuleFile_:ReadMarkdownData]],
! [[FortranModuleFile_:ReadModuleName]],
! [[FortranModuleFile_:ReadModuleDir]]

INTERFACE
  MODULE SUBROUTINE obj_ReadModuleFile(obj)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
  END SUBROUTINE obj_ReadModuleFile
END INTERFACE

!----------------------------------------------------------------------------
!                                       ReadModuleName@ReadModuleFileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Read the module name from the source file
!
! Searches the source for the `MODULE` statement.
! It stores the word after `MODULE` in `obj%moduleName`.
!
! The statement has one word after `MODULE`. A comment can follow it.
! The search skips statements with more words, such as
! `MODULE SUBROUTINE`, `MODULE FUNCTION` and `MODULE PROCEDURE`.
!
! If no `MODULE` statement exists, `isFound` is `.FALSE.` and
! `obj%moduleName` is unchanged.
!
! @note
! The search keyword is case sensitive. Write it as `MODULE`.
! @endnote
!
! Changes:
!
! - 2026-12-15: skips module procedures; drops a comment after the name
!   (issue #783).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadModuleName_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/ReadModuleName_test_2.F90)
!
! See also: [[FortranModuleFile_:ReadModuleDir]]

INTERFACE
  MODULE SUBROUTINE obj_ReadModuleName(obj, lineLoc, numLineRead, isFound)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when the module name is found
  END SUBROUTINE obj_ReadModuleName
END INTERFACE

!----------------------------------------------------------------------------
!                                       ReadModuleDir@ReadModuleFileMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Set the module directory from the module name
!
! Sets `obj%moduleDir` to the part of `obj%moduleName` before the first
! underscore. If the name has no underscore, `obj%moduleDir` is the
! whole name. If `obj%moduleName` is empty, nothing is done.
!
! - `foo_Class` gives `foo`
! - `foo_Method` gives `foo`
! - `foo_Methods` gives `foo`
! - `fooUtility` gives `fooUtility`
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadModuleDir_test_1.F90)
!
! See also: [[FortranModuleFile_:ReadModuleName]]

INTERFACE
  MODULE SUBROUTINE obj_ReadModuleDir(obj)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
  END SUBROUTINE obj_ReadModuleDir
END INTERFACE

!----------------------------------------------------------------------------
!                                   ReadMarkdownData@ReadMarkdownDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-01
! summary: Read the markdown data of the `!>` comment block
!
! Finds the next comment block that starts with `!>` and reads it into
! `md`. Blank lines before the block are skipped.
!
! 1. The lines up to the first empty comment line are the front
!    matter. They hold fields such as `author`, `date` and `summary`.
!    The text after `!>` is the first line of the front matter.
! 2. The comment lines after it are the content.
!
! The reading stops at the first line that is not a comment.
! That line is left unread. `lineLoc` and `numLineRead` do not count it.
! If no `!>` block is found, `md` is unchanged.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadMarkdownData_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/ReadMarkdownData_test_2.F90)
!
! See also: [[FortranModuleFile_:SearchKeywordInCommentAtStart]]

INTERFACE
  MODULE SUBROUTINE obj_ReadMarkdownData(obj, md, lineLoc, numLineRead)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(MarkdownData_), INTENT(INOUT) :: md
    !! markdown data, which will be read by this method
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! location of current line which is being read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! Total number of lines read
  END SUBROUTINE obj_ReadMarkdownData
END INTERFACE

!----------------------------------------------------------------------------
!                                SearchKeywordInCommentAtStart@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Search a keyword at the start of comment lines
!
! Reads forward and checks each comment line. Blank lines are skipped.
! A line matches when it starts with `keyword`. The comment mark `!`
! is part of the line, so `keyword` must include it, for example `!>`.
!
! The search stops in one of three cases.
! It stops at the first match.
! It stops at the first line that is not a comment.
! It stops at the end of the file.
! A line that is not a comment is left unread.
!
! When a line matches, `aline` holds that line.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SearchKeywordInCommentAtStart_test_1.F90)
!
! See also: [[FortranModuleFile_:SearchKeywordInCommentAtStartBack]]

INTERFACE
  MODULE SUBROUTINE obj_SearchKeywordInCommentAtStart( &
    obj, aline, keyword, lineLoc, numLineRead, isFound)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read; the matching line when `isFound` is `.TRUE.`
    CHARACTER(*), INTENT(IN) :: keyword
    !! keyword to search for
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when the keyword is found
  END SUBROUTINE obj_SearchKeywordInCommentAtStart
END INTERFACE

!----------------------------------------------------------------------------
!                            SearchKeywordInCommentAtStartBack@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Search a keyword at the start of comment lines, backward
!
! Reads backward from the current line and checks each comment line.
! A line matches when it starts with `keyword`. The comment mark `!`
! is part of the line, so `keyword` must include it, for example `!>`.
!
! The search stops in one of three cases.
! It stops at the first match.
! It stops at the first line that is not a comment.
! It stops after it checks the first line of the file.
! A blank line is not a comment, so it stops the search.
!
! On return, the file is just before the last line checked.
! So the next read returns that line again, and `lineLoc` does not
! count it. If `lineLoc` is 0 on input, nothing is read.
! `aline` has no leading spaces.
!
! Changes:
!
! - 2026-12-15: checks the first line of the file; ignores leading
!   spaces (issue #780).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SearchKeywordInCommentAtStartBack_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/SearchKeywordInCommentAtStartBack_test_2.F90)
!
! See also: [[FortranModuleFile_:SearchKeywordInCommentAtStart]]

INTERFACE
  MODULE SUBROUTINE obj_SearchKeywordInCommentAtStartBack( &
    obj, aline, keyword, lineLoc, numLineRead, isFound)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read; the matching line when `isFound` is `.TRUE.`
    CHARACTER(*), INTENT(IN) :: keyword
    !! keyword to search for
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it shrinks as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when the keyword is found
  END SUBROUTINE obj_SearchKeywordInCommentAtStartBack
END INTERFACE

!----------------------------------------------------------------------------
!                                 SearchKeywordInSourceAtStart@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Search a keyword at the start of a source line
!
! Reads source lines forward until one starts with `keyword`.
! A source line that ends with `&` is joined with the next line first.
!
! If `readSingleLine` is `.TRUE.`, the method checks one source line
! only. Otherwise it reads on until a match or the end of file.
!
! When a line matches, `aline` holds that line. The keyword is case
! sensitive.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SearchKeywordInSourceAtStart_test_1.F90)
!
! See also: [[FortranModuleFile_:SearchKeywordInCommentAtStart]]

INTERFACE
  MODULE SUBROUTINE obj_SearchKeywordInSourceAtStart( &
    obj, aline, keyword, lineLoc, numLineRead, isFound, readSingleLine)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read; the matching line when `isFound` is `.TRUE.`
    CHARACTER(*), INTENT(IN) :: keyword
    !! keyword to search for
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when the keyword is found
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: readSingleLine
    !! if `.TRUE.`, only one source line is checked; default `.FALSE.`
  END SUBROUTINE obj_SearchKeywordInSourceAtStart
END INTERFACE

!----------------------------------------------------------------------------
!                                              SearchUserTypes@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Search the next user defined type in the module
!
! Reads source lines forward until one starts with a type declaration.
! `caseType` tells which form was found.
!
! - `caseType = 1` for `TYPE :: name`
! - `caseType = 2` for `TYPE, EXTENDS(parent) :: name`
! - `caseType = 3` for `TYPE, ABSTRACT :: name`
!
! When a line matches, `aline` holds that line. The keywords are case
! sensitive and need the spacing shown above.
!
! If nothing is found, `caseType` is 0.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SearchUserTypes_test_1.F90)
!
! See also: [[FortranModuleFile_:SearchUserTypesBack]]

INTERFACE
  MODULE SUBROUTINE obj_SearchUserTypes( &
    obj, aline, lineLoc, numLineRead, isFound, caseType)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read; the matching line when `isFound` is `.TRUE.`
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when a type declaration is found
    INTEGER(I4B), INTENT(OUT) :: caseType
    !! form of the declaration: 1 for `TYPE ::`, 2 for `TYPE, EXTENDS`,
    !! 3 for `TYPE, ABSTRACT`
  END SUBROUTINE obj_SearchUserTypes
END INTERFACE

!----------------------------------------------------------------------------
!                                          SearchUserTypesBack@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Search the previous user defined type in the module
!
! Reads backward from the current line until a line starts with a type
! declaration. `caseType` tells which form was found.
!
! - `caseType = 1` for `TYPE :: name`
! - `caseType = 2` for `TYPE, EXTENDS(parent) :: name`
! - `caseType = 3` for `TYPE, ABSTRACT :: name`
!
! The search ignores leading spaces. It also checks the first line of
! the file. If nothing is found, `caseType` and `lineLoc` are 0.
!
! After a match, the file is just before the matching line.
! So the next read returns that line again, and `lineLoc` does not
! count it. `numLineRead` counts the lines read in backward order.
!
! Changes:
!
! - 2026-12-15: checks the first line of the file; ignores leading
!   spaces; `caseType` is 0 without a match (issue #780).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SearchUserTypesBack_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/SearchUserTypesBack_test_2.F90)
!
! See also: [[FortranModuleFile_:SearchUserTypes]]

INTERFACE
  MODULE SUBROUTINE obj_SearchUserTypesBack( &
    obj, aline, lineLoc, numLineRead, isFound, caseType)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read; the matching line when `isFound` is `.TRUE.`
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it shrinks as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when a type declaration is found
    INTEGER(I4B), INTENT(OUT) :: caseType
    !! form of the declaration: 1 for `TYPE ::`, 2 for `TYPE, EXTENDS`,
    !! 3 for `TYPE, ABSTRACT`
  END SUBROUTINE obj_SearchUserTypesBack
END INTERFACE

!----------------------------------------------------------------------------
!                                              SearchProcedures@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Search the next interface block in the module
!
! Reads source lines forward until one starts with an interface
! declaration. `caseType` tells which form was found.
!
! - `caseType = 1` for `INTERFACE`
! - `caseType = 2` for `ABSTRACT INTERFACE`
!
! A generic block that only lists names is skipped. Its first statement
! starts with `MODULE PROCEDURE` or `PROCEDURE`. A named block with an
! interface body, such as `MODULE SUBROUTINE`, is found.
!
! When a line matches, `aline` holds that line. The keywords are case
! sensitive. The next read returns the first statement of the block.
!
! If nothing is found, `caseType` is 0.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SearchProcedures_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/SearchProcedures_test_2.F90)
!
! See also: [[FortranModuleFile_:SearchProceduresBack]]

INTERFACE
  MODULE SUBROUTINE obj_SearchProcedures( &
    obj, aline, lineLoc, numLineRead, isFound, caseType)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read; the matching line when `isFound` is `.TRUE.`
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when an interface declaration is found
    INTEGER(I4B), INTENT(OUT) :: caseType
    !! form of the declaration: 1 for `INTERFACE`,
    !! 2 for `ABSTRACT INTERFACE`
  END SUBROUTINE obj_SearchProcedures
END INTERFACE

!----------------------------------------------------------------------------
!                                          SearchProceduresBack@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Search the previous interface block in the module
!
! Reads backward from the current line and looks for the start of an
! interface block. A line matches when it starts with `INTERFACE` or
! `ABSTRACT INTERFACE`.
!
! The search is case sensitive and ignores leading spaces. It also
! checks the first line of the file. If nothing is found, `caseType`
! and `lineLoc` are 0.
!
! After a match, the file is just before the matching line.
! So the next read returns that line again, and `lineLoc` does not
! count it.
!
! Changes:
!
! - 2026-12-15: checks the first line of the file; ignores leading
!   spaces; `caseType` is 0 without a match (issue #780).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SearchProceduresBack_test_1.F90)
!
! See also: [[FortranModuleFile_:SearchProcedures]]

INTERFACE
  MODULE SUBROUTINE obj_SearchProceduresBack( &
    obj, aline, lineLoc, numLineRead, isFound, caseType)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read; the matching line when `isFound` is `.TRUE.`
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it shrinks as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when a matching line is found
    INTEGER(I4B), INTENT(OUT) :: caseType
    !! 1 for `INTERFACE`, 2 for `ABSTRACT INTERFACE`;
    !! 0 when `isFound` is `.FALSE.`
  END SUBROUTINE obj_SearchProceduresBack
END INTERFACE

!----------------------------------------------------------------------------
!                                          SkipBlankLinesBack@SearchMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Skip blank lines, moving backward in the file
!
! Moves backward from the current line over blank lines.
! It stops at the first line that is not blank, or at the first line of
! the file.
! On return, `lineLoc` is smaller than on input when a line was skipped.
! The line that is not blank is left unread, so the next read returns
! it again.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/SkipBlankLinesBack_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SkipBlankLinesBack( &
    obj, aline, lineLoc, numLineRead)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(INOUT) :: aline
    !! the last line read
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it shrinks as blank lines are skipped
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
  END SUBROUTINE obj_SkipBlankLinesBack
END INTERFACE

!----------------------------------------------------------------------------
!                                  ReadUseStatement@ReadUseStatementsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Read the use statements of the module
!
! Reads forward from the current line and collects the module name of
! each `USE` statement. The names are stored in `obj%moduleUsed`,
! separated by line feed characters. Each module is listed once.
! Comment lines and preprocessor lines that start with `#` are skipped.
!
! The reading stops in one of three cases.
!
! 1. It stops at an `IMPLICIT` statement, which is consumed.
! 2. It stops at any other statement. That statement and the comments
!    before it are left unread, and `lineLoc` does not count them.
! 3. It stops at the end of the file.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadUseStatements_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/ReadUseStatements_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_ReadUseStatements(obj, lineLoc, numLineRead)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
  END SUBROUTINE obj_ReadUseStatements
END INTERFACE

!----------------------------------------------------------------------------
!                                            ReadFortranLine@ReadLineMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Read one Fortran statement, joining continuation lines
!
! Reads forward and returns the next Fortran statement in `aline`.
! Blank lines are skipped. Leading and trailing spaces are removed.
!
! If a line ends with `&`, the next line is read and joined to it.
! The joined lines are separated by a line feed character.
!
! Comment lines are skipped when `readSingleLine` is `.FALSE.`.
! If `readSingleLine` is `.TRUE.`, the routine stops at a comment line.
! It returns that line in `aline` and sets `isFound` to `.FALSE.`.
!
! At the end of the file, `isFound` is `.FALSE.`.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadFortranLine_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ReadFortranLine(obj, aline, lineLoc, numLineRead, &
                                        isFound, readSingleLine)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(OUT) :: aline
    !! the statement read; continuation lines are joined
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when a statement is read
    LOGICAL(LGT), INTENT(IN) :: readSingleLine
    !! if `.TRUE.`, the routine stops at a comment line instead of
    !! skipping it
  END SUBROUTINE obj_ReadFortranLine
END INTERFACE

!----------------------------------------------------------------------------
!                                          ReadDocCommentLine@ReadLineMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Read a block of consecutive doc comment lines
!
! Reads forward and joins all consecutive lines that start with
! `docString`. The usual value of `docString` is `!!`.
! Leading and trailing spaces are removed from each line.
! The joined lines are separated by a line feed character.
!
! The reading stops at the end of the file.
! It also stops at a blank line.
! It also stops at a line that does not start with `docString`.
! A blank line is consumed. The other line is left unread.
! `lineLoc` and `numLineRead` do not count the line left unread.
! `isFound` is `.TRUE.` when at least one doc line is read.
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadDocCommentLine_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ReadDocCommentLine( &
    obj, aline, lineLoc, numLineRead, isFound, docString)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(String), INTENT(OUT) :: aline
    !! the doc comment lines read, joined
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when at least one doc line is read
    CHARACTER(*), INTENT(IN) :: docString
    !! prefix of a doc comment line, for example `!!`
  END SUBROUTINE obj_ReadDocCommentLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-04
! summary: Display the content of a Fortran module file object
!
! Prints `msg`, then the module name, the module directory, the used
! modules and the markdown data.
! After that it prints every user type and every procedure that is
! stored in `obj`.
!
! Changes:
!
! - 2026-12-15: `unitNo` is `INTENT(IN)`, so it can be a constant
!   (issue #783).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/Display_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is standard output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                       GenerateMarkdownDocs@MarkdownMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-04
! summary: Generate markdown docs for the data stored in the object
!
! Writes markdown files in the directory `obj%moduleDir`.
! The path is relative to the current directory. The routine creates
! the directory if it does not exist, and replaces existing files.
!
! Each user type and each procedure gets its own file, `<name>.md`.
! The file `_index.md` has these parts:
!
! 1. The front matter and the content of the module markdown data.
!    If the content is empty, a heading with `obj%moduleDir` is written.
! 2. A section "Used modules", if `obj%moduleUsed` is not empty.
! 3. A section "User types" with a link to each user type.
! 4. A section "Procedures" with a link to each procedure.
!
! @note
! `obj%moduleDir` must not be empty. Call `ReadModuleFile` first.
! Modules with the same `moduleDir`, such as `Foo_Class` and
! `Foo_Method`, write the same `_index.md`.
! The routine changes the current directory while it writes, and
! restores it at the end.
! @endnote
!
! Changes:
!
! - 2026-12-15: writes in `obj%moduleDir`, not in the current
!   directory; closes `_index.md` (issue #782).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/GenerateMarkdownDocs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GenerateMarkdownDocs(obj)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file, already parsed
  END SUBROUTINE obj_GenerateMarkdownDocs
END INTERFACE

!----------------------------------------------------------------------------
!                                         ReadUserTypes@ReadUserTypesMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Read the user defined types of the module
!
! Reads forward from the current line and stores each user defined
! type in `obj%userTypes`.
!
! 1. Free the user types of an earlier read.
! 2. Count the user types in the file and allocate `obj%userTypes`.
! 3. Search the next user type and parse its first line.
! 4. Read its markdown data, its fields and its methods.
! 5. Parse the closing line of the type.
!
! Steps 3 to 5 repeat for each type.
! They stop early if a type or its closing line is not found.
! `obj%userTypes` holds only the types that were read in full.
! Types before `lineLoc` are not read.
!
! Changes:
!
! - 2026-12-15: can be called again; the size of `obj%userTypes` is the
!   number of types read (issue #781).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadUserTypes_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/ReadUserTypes_test_2.F90)
! - [test 3](|classes|FortranModuleFile/examples/ReadUserTypes_test_3.F90)
! - [test 4](|classes|FortranModuleFile/examples/ReadUserTypes_test_4.F90)

INTERFACE
  MODULE SUBROUTINE obj_ReadUserTypes(obj, lineLoc, numLineRead)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
  END SUBROUTINE obj_ReadUserTypes
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalUserTypes@UserTypesMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Get the total number of user types in the file
!
! Returns the number of user defined types in the whole file.
! A line counts when it starts with `TYPE ::`, `TYPE, EXTENDS` or
! `TYPE, ABSTRACT`. Blank and comment lines are skipped.
!
! The routine reads the file from the top. Afterwards it moves the file
! back to line `lineLoc`, so the caller can go on reading from there.
!
! Returns:
!   ans : INTEGER(I4B) - number of user types
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/GetTotalUserTypes_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetTotalUserTypes(obj, lineLoc) RESULT(ans)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    INTEGER(I4B), INTENT(IN) :: lineLoc
    !! number of the current line; the file is moved back to this line
    INTEGER(I4B) :: ans
    !! number of user types
  END FUNCTION obj_GetTotalUserTypes
END INTERFACE

!----------------------------------------------------------------------------
!                                 GetTotalFieldsInUserTypes@UserTypesMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Get the total number of fields in a user type
!
! Counts the fields of the user type that starts at the current line.
! It reads forward and counts each statement that declares a component.
! It skips comment lines, preprocessor lines that start with `#`, and
! the statements `PUBLIC`, `PRIVATE` and `SEQUENCE`.
!
! The count stops at `CONTAINS` or `END TYPE`.
! Afterwards the file is moved back to where it was before the call.
!
! Returns:
!   ans : INTEGER(I4B) - number of fields
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/GetTotalFieldsInUserType_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/GetTotalFieldsInUserType_test_2.F90)

INTERFACE
  MODULE FUNCTION obj_GetTotalFieldsInUserType(obj) RESULT(ans)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file, positioned inside a user type
    INTEGER(I4B) :: ans
    !! number of fields
  END FUNCTION obj_GetTotalFieldsInUserType
END INTERFACE

!----------------------------------------------------------------------------
!                                 GetTotalMethodsInUserTypes@UserTypesMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Get total number of Methods in a user defined data types
!
! Counts the methods of the user type that starts at the current line.
! It reads forward and counts each source line that starts with
! `PROCEDURE`, `GENERIC` or `FINAL`. Comment lines are skipped.
!
! The count stops at `END TYPE`.
! Afterwards the file is moved back to where it was before the call.
!
! Returns:
!   ans : INTEGER(I4B) - number of methods
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/GetTotalMethodsInUserType_test_1.F90)
!
! See also: [[FortranModuleFile_:GetTotalFieldsInUserType]]

INTERFACE
  MODULE FUNCTION obj_GetTotalMethodsInUserType(obj) RESULT(ans)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file, positioned inside a user type
    INTEGER(I4B) :: ans
    !! number of methods
  END FUNCTION obj_GetTotalMethodsInUserType
END INTERFACE

!----------------------------------------------------------------------------
!                                        ReadFieldInUserType@UserTypesMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Read field entry in usertype definition block
!
! Reads one field declaration of a user type.
!
! 1. It skips lines that start with `PUBLIC`, `PRIVATE`, `CONTAINS`,
!    `SEQUENCE` or `#`.
! 2. It reads the next Fortran statement and stores it as the name
!    of `val`.
! 3. It reads the `!!` comment lines after the statement and stores
!    them as the documentation of `val`.
!
! If no statement is found, `val` is not changed.
! A field without a `!!` comment gets an empty documentation.
!
! Changes:
!
! - 2026-12-15: `isFound` is `.TRUE.` also for a field without a `!!`
!   comment (issue #778).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadFieldInUserType_test_1.F90)
!
! See also: [[FortranModuleFile_:GetTotalFieldsInUserType]]

INTERFACE
  MODULE SUBROUTINE obj_ReadFieldInUserType(obj, val, lineLoc, numLineRead, &
                                            isFound)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(UserTypeEntry_), INTENT(INOUT) :: val
    !! the field entry; this routine sets its name and documentation
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when a field is read
  END SUBROUTINE obj_ReadFieldInUserType
END INTERFACE

!----------------------------------------------------------------------------
!                                       ReadProcedures@ReadProceduresMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: read procedures from the module file
!
! Reads the procedure interface blocks of the module and stores them
! in `obj%procs`.
!
! 1. It frees the procedures of an earlier read.
! 2. It counts the interface blocks in the file and allocates
!    `obj%procs`.
! 3. For each block, it reads the `INTERFACE` line, the `SUBROUTINE`
!    or `FUNCTION` line, the argument declarations with their `!!`
!    comments, and the closing `END` lines.
!
! Generic blocks that only list `MODULE PROCEDURE` names are skipped.
! The routine stops early if the file ends before all blocks are read.
! `obj%procs` holds only the procedures that were read in full.
! Blocks before `lineLoc` are not read.
!
! Changes:
!
! - 2026-12-15: can be called again; the size of `obj%procs` is the
!   number of procedures read (issue #781).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadProcedures_test_1.F90)
! - [test 2](|classes|FortranModuleFile/examples/ReadProcedures_test_2.F90)
! - [test 3](|classes|FortranModuleFile/examples/ReadProcedures_test_3.F90)
!
! See also: [[FortranModuleFile_:GetTotalProcedures]],
! [[FortranModuleFile_:ReadArgInProcedure]]

INTERFACE
  MODULE SUBROUTINE obj_ReadProcedures(obj, lineLoc, numLineRead)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! total number of lines read
  END SUBROUTINE obj_ReadProcedures
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetTotalProcedures@ProceduresMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Get total number of procedures defined in the module file
!
! Counts the procedure interface blocks in the whole file.
! It rewinds the file and reads it from the first line.
! It counts the blocks that [[FortranModuleFile_:SearchProcedures]]
! finds. So a generic block that only lists `MODULE PROCEDURE` names is
! not counted.
!
! Afterwards the file is moved to line `lineLoc`, the position
! before the call.
!
! Returns:
!   ans : INTEGER(I4B) - number of interface blocks
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/GetTotalProcedures_test_1.F90)
!
! See also: [[FortranModuleFile_:ReadProcedures]]

INTERFACE
  MODULE FUNCTION obj_GetTotalProcedures(obj, lineLoc) RESULT(ans)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    INTEGER(I4B), INTENT(IN) :: lineLoc
    !! number of the current line; the file returns to it after counting
    INTEGER(I4B) :: ans
    !! number of interface blocks in the file
  END FUNCTION obj_GetTotalProcedures
END INTERFACE

!----------------------------------------------------------------------------
!                                 GetTotalArgsInProcedures@ProceduresMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Get total number of Args in the procedure
!
! Counts the declarations of one procedure interface body.
! The file must be positioned just after the `SUBROUTINE` or `FUNCTION`
! line of the procedure.
!
! The routine reads forward and counts each source line that starts
! with `TYPE(`, `CLASS(`, `INTEGER(`, `REAL(`, `LOGICAL(`,
! `CHARACTER(` or `PROCEDURE(`. Comment lines are skipped.
! The count stops at `END SUBROUTINE` or `END FUNCTION`.
! Afterwards the file is moved back to where it was before the call.
!
! @note
! The count includes the declaration of the function result, if the
! result has one of the types above.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - number of declarations
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/GetTotalArgsInProcedure_test_1.F90)
!
! See also: [[FortranModuleFile_:ReadArgInProcedure]]

INTERFACE
  MODULE FUNCTION obj_GetTotalArgsInProcedure(obj) RESULT(ans)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file, positioned inside a procedure interface
    INTEGER(I4B) :: ans
    !! number of argument declarations
  END FUNCTION obj_GetTotalArgsInProcedure
END INTERFACE

!----------------------------------------------------------------------------
!                                       ReadArgInProcedure@ProceduresMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Read Arg entry in a procedure block
!
! Reads one argument declaration of a procedure interface body.
!
! 1. It reads the next Fortran statement and stores it as the name
!    of `val`.
! 2. It reads the `!!` comment lines after the statement and stores
!    them as the documentation of `val`.
!
! If no statement is found, `val` is not changed.
! An argument without a `!!` comment gets an empty documentation.
!
! Changes:
!
! - 2026-12-15: `isFound` is `.TRUE.` also for an argument without a
!   `!!` comment (issue #778).
!
! Examples
!
! - [test 1](|classes|FortranModuleFile/examples/ReadArgInProcedure_test_1.F90)
!
! See also: [[FortranModuleFile_:GetTotalArgsInProcedure]]

INTERFACE
  MODULE SUBROUTINE obj_ReadArgInProcedure(obj, val, lineLoc, numLineRead, &
                                           isFound)
    CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
    !! Fortran module file
    TYPE(ProcedureEntry_), INTENT(INOUT) :: val
    !! the argument entry; this routine sets its name and documentation
    INTEGER(I4B), INTENT(INOUT) :: lineLoc
    !! number of the current line; it grows as lines are read
    INTEGER(I4B), INTENT(OUT) :: numLineRead
    !! number of lines read
    LOGICAL(LGT), INTENT(OUT) :: isFound
    !! `.TRUE.` when an argument is read
  END SUBROUTINE obj_ReadArgInProcedure
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FortranModuleFile_Class

