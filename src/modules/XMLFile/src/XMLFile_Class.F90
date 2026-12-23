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

MODULE XMLFile_Class
USE GlobalData
USE String_Class, ONLY: String
USE AbstractFile_Class
USE XMLTag_Class
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE
!!
!!
!!
PUBLIC :: xmlTag_

!----------------------------------------------------------------------------
!                                                              XMLFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: File to handle XML format.
!
! `XMLFile_` reads, stores and writes an XML file.
! It extends `AbstractFile_`.
! The file content forms a tree of `XMLTag_` objects.
! The `root` component points to the top of this tree.
!
! A typical session has three steps.
!
! 1. Call `Initiate` with a file name and an access mode.
! 2. Call `Import` to read the file, or fill `root` and call `Export`.
! 3. Call `Deallocate` to release the data and close the file.
!
! @note
! The finalizer calls `Deallocate`. A file that goes out of scope
! therefore closes, and its tree no longer holds memory.
! @endnote

TYPE, EXTENDS(AbstractFile_) :: XMLFile_
  PRIVATE
  LOGICAL(LGT), PUBLIC :: isInitiated = .FALSE.
    !! `.TRUE.` after `Initiate` has run
  INTEGER(I4B), PUBLIC :: unitNo = -1
    !! The unit number assigned to the file
  REAL(DFP) :: version = 1.0_DFP
    !! The XML version
  CHARACTER(32) :: encoding = 'UTF-8'
    !! The encoding name in the XML declaration: `UTF-8` or `US-ASCII`
  TYPE(String) :: style_sheet
    !! Link to the XSL style sheet; written by `Export` when not empty
  LOGICAL(LGT) :: standalone = .FALSE.
    !! The `standalone` flag of the XML declaration
  LOGICAL(LGT) :: newstat = .FALSE.
    !! The 'new' status of a file
  LOGICAL(LGT) :: overwriteStat = .FALSE.
    !! When .TRUE., file data can be overwritten
  TYPE(String) :: fullname
    !! full name of the file
  TYPE(XMLTag_), PUBLIC, POINTER :: root => NULL()
    !! The root XML element of the file
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => xmlFile_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => xmlFile_Deallocate
  FINAL :: xmlFile_Final
  PROCEDURE, PUBLIC, PASS(obj) :: OPEN => xmlFile_Open
  PROCEDURE, PUBLIC, PASS(obj) :: CLOSE => xmlFile_Close
  PROCEDURE, PUBLIC, PASS(obj) :: Delete => xmlFile_Delete
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => xmlFile_Import
  PROCEDURE, PUBLIC, PASS(obj) :: Export => xmlFile_Export
  PROCEDURE, PUBLIC, PASS(Obj) :: setNewStat => xmlFile_setNewStat
  PROCEDURE, PUBLIC, PASS(Obj) :: setOverwriteStat => &
    xmlFile_setOverwriteStat
  PROCEDURE, PUBLIC, PASS(Obj) :: isNew => xmlFile_isNew
  PROCEDURE, PUBLIC, PASS(obj) :: isOverwrite => xmlFile_isOverwrite
  PROCEDURE, PUBLIC, PASS(Obj) :: isFormatted => xmlFile_isFormatted
  PROCEDURE, PUBLIC, PASS(obj) :: parseXMLDeclaration => &
    xmlFile_parseXMLDeclaration
  PROCEDURE, PUBLIC, PASS(obj) :: BuildCache => xmlFile_BuildCache
  PROCEDURE, PUBLIC, PASS(obj) :: Display => xmlFile_Display
END TYPE XMLFile_

PUBLIC :: XMLFile_

!----------------------------------------------------------------------------
!                                                        XMLFilePointer_
!----------------------------------------------------------------------------

TYPE :: XMLFilePointer_
  CLASS(XMLFile_), POINTER :: ptr => NULL()
END TYPE XMLFilePointer_

PUBLIC :: XMLFilePointer_

!----------------------------------------------------------------------------
!                                              Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-09
! summary: Initiates an `XMLFile_` object for a given file name and mode.
!
! This routine records the file name and the access mode.
! It does not open the file; call `Open` or `Import` for that.
! It also allocates the `root` tag.
!
! The `mode` argument is not case sensitive. It can be one of these.
!
! - `"READ"`: read access. The file must exist.
! - `"WRITE"`: write access. The file must exist.
! - `"OVERWRITE"`: read and write access. The file must exist.
! - `"NEW"`: read and write access. Opening the file creates it and
!   replaces an existing file.
!
! A debug build raises an error in these cases.
!
! - The object is already initiated. The routine then returns.
! - The mode is unknown.
! - The mode needs the file, but the file does not exist.
!
! Changes:
!   - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Initiate_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Initiate_test_2.F90)
!
! See also: [[xmlFile_Open]], [[xmlFile_Import]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Initiate(obj, filename, mode)
    CLASS(xmlFile_), INTENT(INOUT) :: obj
    !! the XML file object
    CHARACTER(*), INTENT(IN) :: filename
    !! full name of the file, with its path and extension
    CHARACTER(*), INTENT(IN) :: mode
    !! access mode: `"READ"`, `"WRITE"`, `"NEW"` or `"OVERWRITE"`
  END SUBROUTINE xmlFile_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                        Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Frees the data of the file and closes it.
!
! This routine frees the `root` tag tree and resets the file settings.
! It also closes the file.
! If `delete` is `.TRUE.`, it deletes the file from the disk instead.
! After the call, the object is no longer initiated.
!
! If the object is not initiated, the routine resets the settings too.
! In this case it does not touch any file.
!
! @warning
! Any value of `delete` other than `.TRUE.` keeps the file.
! With `delete` set to `.TRUE.`, you lose the file.
! @endwarning
!
! Changes:
!   - 2026-12-15: resets `standalone` and `style_sheet` too
!   - 2026-12-15: resets an object that is not initiated
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Deallocate_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Deallocate_test_2.F90)
! - [test 3](|classes|XMLFile/examples/Deallocate_test_3.F90)
!
! See also: [[xmlFile_Close]], [[xmlFile_Delete]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Deallocate(obj, delete)
    CLASS(xmlFile_), INTENT(INOUT) :: obj
    !! the XML file object
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: delete
    !! if `.TRUE.`, the routine deletes the file; default `.FALSE.`
  END SUBROUTINE xmlFile_Deallocate
END INTERFACE

PUBLIC :: xmlFile_Deallocate

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Finalizer of `XMLFile_`.
!
! The compiler calls this routine when an `XMLFile_` object goes out
! of scope. It calls `Deallocate`. This closes the file and keeps it.
!
! See also: [[xmlFile_Deallocate]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Final(obj)
    TYPE(xmlFile_), INTENT(INOUT) :: obj
    !! the XML file object
  END SUBROUTINE xmlFile_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Open@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Opens the XML file.
!
! Call `Initiate` first. A debug build raises an error if you did
! not, if the file is already open, or if opening the file fails.
!
! The routine opens a sequential, formatted file with `UTF-8` encoding.
! The access follows the mode given to `Initiate`.
!
! 1. If the file is not new, it must exist.
! 2. If the file is new and may be overwritten, the routine creates it
!    or replaces it.
! 3. If the file is new and may not be overwritten, the routine
!    creates it.
!
! For a new file, the routine also creates its directory.
!
! Changes:
!   - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Open_test_1.F90)
!
! See also: [[xmlFile_Initiate]], [[xmlFile_Close]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Open(obj)
    CLASS(xmlFile_), INTENT(INOUT) :: obj
    !! the XML file object, already initiated
  END SUBROUTINE xmlFile_Open
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Close@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Closes the XML file.
!
! If the file is not open, the routine does nothing.
! The data in `root` stays in memory.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Open_test_1.F90)
!
! See also: [[xmlFile_Open]], [[xmlFile_Deallocate]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Close(obj)
    CLASS(xmlFile_), INTENT(INOUT) :: obj
    !! the XML file object
  END SUBROUTINE xmlFile_Close
END INTERFACE

PUBLIC :: XMLFile_Close

!----------------------------------------------------------------------------
!                                                   Delete@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Closes the XML file and deletes it from the disk.
!
! If the file is not open, the routine opens it first and then deletes
! it. The data in `root` stays in memory.
!
! @warning
! You lose the file. This cannot be undone.
! @endwarning
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Delete_test_1.F90)
!
! See also: [[xmlFile_Close]], [[xmlFile_Deallocate]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Delete(obj)
    CLASS(xmlFile_), INTENT(INOUT) :: obj
    !! the XML file object
  END SUBROUTINE xmlFile_Delete
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Writes the XML tree of the object to a file.
!
! The routine creates the file `filename`, and replaces it if it exists.
! It writes these parts in order.
!
! 1. The XML declaration, with the version and the encoding.
! 2. The style sheet line, if `style_sheet` is not empty.
! 3. The tag tree, starting at `root`.
!
! If `root` is not associated, the routine does nothing.
!
! @note
! The routine does not change `obj` or use its own file.
! @endnote
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Export_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Export_test_2.F90)
!
! See also: [[xmlFile_Import]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Export(obj, filename)
    CLASS(xmlFile_), INTENT(IN) :: obj
    !! the XML file object that holds the tree
    CHARACTER(*), INTENT(IN) :: filename
    !! full name of the file to write
  END SUBROUTINE xmlFile_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Prints the state and the content of the XML file object.
!
! The first line holds `msg` and tells whether the object is initiated.
! If it is not, the routine prints nothing else.
! Otherwise it prints the file name, the path, the access flags, the
! XML settings and the tag tree below `root`.
!
! Changes:
!   - 2026-12-15: prints `msg` at the start of the first line
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Display_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Display_test_2.F90)
! - [test 3](|classes|XMLFile/examples/Display_test_3.F90)

INTERFACE
  MODULE SUBROUTINE xmlFile_Display(obj, msg, unitNo)
    CLASS(XMLFile_), INTENT(IN) :: obj
    !! the XML file object
    CHARACTER(*), INTENT(IN) :: msg
    !! text printed at the start of the first line
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number to print to; default is the screen
  END SUBROUTINE xmlFile_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Reads an XML file into the tag tree `root`.
!
! The routine does these steps.
!
! 1. If the object is not initiated, it initiates it with `filename` in
!    `"READ"` mode.
! 2. If the file is not open, it opens it.
! 3. It reads the XML declaration.
! 4. It parses the tags and builds the tree under `root`.
! 5. It closes the file.
!
! If the object is already initiated, the routine reads the file given to
! `Initiate`. In this case `filename` is not needed. If it is present, it
! must be the same text as the name given to `Initiate`.
!
! A debug build raises an error if the file has no read access, or if the
! numbers of `<` and `>` characters differ.
!
! A debug build also raises an error in these cases. It then reads
! nothing and changes no file.
!
! - The object is not initiated and `filename` is absent.
! - The object is initiated with another file name.
! - The object has the mode `"NEW"` and the file is not open. Opening it
!   would empty the file.
!
! Classes that extend `XMLFile_` can call this routine too. It closes the
! file without calling their own `Close`, so it writes no end tags.
!
! Changes:
!   - 2026-12-15: works for the classes that extend `XMLFile_`
!   - 2026-12-15: `filename` is optional, and a debug build checks it
!   - 2026-12-15: removes blanks and line endings around the content
!   - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Import_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Import_test_2.F90)
! - [test 3](|classes|XMLFile/examples/Import_test_3.F90)
! - [test 4](|classes|XMLFile/examples/Import_test_4.F90)
! - [test 5](|classes|XMLFile/examples/Import_test_5.F90)
! - [test 6](|classes|XMLFile/examples/Import_test_6.F90)
!   with an exported file
!
! See also: [[xmlFile_Export]], [[xmlFile_Initiate]]

INTERFACE
  MODULE SUBROUTINE xmlFile_Import(obj, filename)
    CLASS(xmlFile_), INTENT(INOUT) :: obj
    !! the XML file object
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! full name of the file; required when `obj` is not initiated
  END SUBROUTINE xmlFile_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                              ParseXMLDeclaration@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Reads the XML declaration of the open file.
!
! The routine reads the first tag of the file. If that tag is an XML
! declaration, it stores the version, the encoding and the `standalone`
! flag in `obj`. If the first tag is not an XML declaration, the
! routine changes nothing.
!
! The declaration can hold these attributes, in this order.
!
! - `version`: required and first. The routine supports versions `1.x`.
! - `encoding`: optional. The routine supports `UTF-8` and `US-ASCII`.
! - `standalone`: optional. The value is `yes` or `no`.
!
! A debug build raises an error in these cases.
!
! - It finds no tag.
! - The tag has no closing `>`.
! - Text other than white space comes before the first tag.
! - The version or the encoding is not supported.
! - An attribute is unknown, or the number of attributes is wrong.
!
! @note
! The file must be open, and it stays open. [[xmlFile_Open]] reads every
! file as `UTF-8`. This also works for `US-ASCII`, which is a subset of
! `UTF-8`.
! @endnote
!
! Changes:
!   - 2026-12-15: accepts `US-ASCII` files and never reopens the file
!   - 2026-12-15: reads a first tag of any length correctly
!   - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/ParseXMLDeclaration_test_1.F90)
! - [test 2](|classes|XMLFile/examples/ParseXMLDeclaration_test_2.F90)
! - [test 3](|classes|XMLFile/examples/ParseXMLDeclaration_test_3.F90)
!
! See also: [[xmlFile_Import]], [[xmlFile_Export]]

INTERFACE
  MODULE SUBROUTINE xmlFile_parseXMLDeclaration(obj)
    CLASS(XMLFile_), INTENT(INOUT) :: obj
    !! the XML file object, already open
  END SUBROUTINE xmlFile_parseXMLDeclaration
END INTERFACE

!----------------------------------------------------------------------------
!                                                      buildCache@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-08
! summary: Reads the whole open file into an array of characters.
!
! The routine reads the file from the start and stores each character
! in `fileCache`. Each line ends with a line feed. The routine drops the
! blanks at the end of a line.
!
! If the file is empty, `nchars` is `-1` and `fileCache` stays
! unallocated. Otherwise `SIZE(fileCache)` equals `nchars`.
!
! The routine frees an allocated `fileCache` first. It closes the
! file at the end.
!
! @note
! The file must be open before the call.
! @endnote
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/BuildCache_test_1.F90)
!
! See also: [[xmlFile_Import]]

INTERFACE
  MODULE SUBROUTINE xmlFile_BuildCache(obj, nchars, fileCache)
    CLASS(XMLFile_), INTENT(INOUT) :: obj
    !! the XML file object, already open
    INTEGER(I4B), INTENT(OUT) :: nchars
    !! number of characters in the cache; `-1` if the file is empty
    CHARACTER(1), ALLOCATABLE, INTENT(INOUT) :: fileCache(:)
    !! the characters of the file, `SIZE(fileCache) = nchars`
  END SUBROUTINE xmlFile_BuildCache
END INTERFACE

!----------------------------------------------------------------------------
!                                                     setNewStat@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Sets whether the XML file is new.
!
! A new file does not exist yet. [[xmlFile_Open]] creates it.
! A file that is not new must exist when you open it.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetNewStat_test_1.F90)
!
! See also: [[xmlFile_isNew]], [[xmlFile_setOverwriteStat]]

INTERFACE
  MODULE SUBROUTINE xmlFile_setNewStat(obj, bool)
    CLASS(XMLFile_), INTENT(INOUT) :: obj
    !! the XML file object
    LOGICAL(LGT), INTENT(IN) :: bool
    !! `.TRUE.` if the file is new
  END SUBROUTINE xmlFile_setNewStat
END INTERFACE

!----------------------------------------------------------------------------
!                                              setOverwriteStat@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Sets whether an existing file may be overwritten.
!
! The flag matters for a new file alone. If it is `.TRUE.`,
! [[xmlFile_Open]] replaces an existing file of the same name.
! Otherwise it creates the file.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetOverwriteStat_test_1.F90)
!
! See also: [[xmlFile_isOverwrite]], [[xmlFile_setNewStat]]

INTERFACE
  MODULE SUBROUTINE xmlFile_setOverwriteStat(obj, bool)
    CLASS(XMLFile_), INTENT(INOUT) :: obj
    !! the XML file object
    LOGICAL(LGT), INTENT(IN) :: bool
    !! `.TRUE.` if the file may be overwritten
  END SUBROUTINE xmlFile_setOverwriteStat
END INTERFACE

!----------------------------------------------------------------------------
!                                                          isNew@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-06
! summary: Returns `.TRUE.` if the XML file is new.
!
! Returns:
!   ans : LOGICAL(LGT) - the new flag of the file
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetNewStat_test_1.F90)
!
! See also: [[xmlFile_setNewStat]]

INTERFACE
  MODULE PURE FUNCTION xmlFile_isNew(obj) RESULT(Ans)
    CLASS(XMLFile_), INTENT(IN) :: obj
    !! the XML file object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the file is new
  END FUNCTION xmlFile_isNew
END INTERFACE

!----------------------------------------------------------------------------
!                                                    isOverwrite@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns `.TRUE.` if the XML file may be overwritten.
!
! Returns:
!   ans : LOGICAL(LGT) - the overwrite flag of the file
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetOverwriteStat_test_1.F90)
!
! See also: [[xmlFile_setOverwriteStat]]

INTERFACE
  MODULE PURE FUNCTION xmlFile_isOverwrite(obj) RESULT(Ans)
    CLASS(XMLFile_), INTENT(IN) :: obj
    !! the XML file object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the file may be overwritten
  END FUNCTION xmlFile_isOverwrite
END INTERFACE

!----------------------------------------------------------------------------
!                                                    isFormatted@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns `.TRUE.` because an XML file is always formatted.
!
! XML files are text files, so this function always returns `.TRUE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - always `.TRUE.`
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Initiate_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION xmlFile_isFormatted(obj) RESULT(ans)
    CLASS(XMLFile_), INTENT(IN) :: obj
    !! the XML file object
    LOGICAL(LGT) :: ans
    !! always `.TRUE.`
  END FUNCTION xmlFile_isFormatted
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE XMLFile_Class
