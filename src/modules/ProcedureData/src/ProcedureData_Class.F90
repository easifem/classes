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
!   - docs
! summary: Stores the data of a procedure interface for generating docs
!
! This module defines the type `ProcedureData_`. It holds the data of one
! procedure interface taken from an easifem module file.
!
! `FortranModuleFile_` uses it. That class reads the module files and
! writes markdown documentation from them.
!
! The module defines these types:
!
! - `ProcedureData_` holds one procedure interface.
! - `ProcedureEntry_` holds one argument line and its doc.
! - `ProcedureEntryPointer_` and `ProcedureDataPointer_` hold pointers
!   to the two types above.

MODULE ProcedureData_Class
USE String_Class, ONLY: String
USE GlobalData, ONLY: I4B, DFP, LGT
USE MarkdownData_Class, ONLY: MarkdownData_
IMPLICIT NONE

PRIVATE
PUBLIC :: ProcedureData_
PUBLIC :: ProcedureEntry_
PUBLIC :: ProcedureEntryPointer_
PUBLIC :: ProcedureDataPointer_

!----------------------------------------------------------------------------
!                                                            ProcedureEntry_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Holds one argument declaration line and its doc comment
!
! This type stores one argument of a procedure interface.
! It keeps the name of the argument and the `!!` comment that
! describes it.
!
! The components are private. Use `SetName` and `SetDoc` to fill them.

TYPE :: ProcedureEntry_
  PRIVATE
  TYPE(String) :: name
  !! name of the argument
  TYPE(String) :: doc
  !! documentation of the argument
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => ProcedureEntry_SetName
  !! Set the name of the argument
  PROCEDURE, PUBLIC, PASS(obj) :: SetDoc => ProcedureEntry_SetDoc
  !! Set the doc of the argument
END TYPE ProcedureEntry_

!----------------------------------------------------------------------------
!                                                      ProcedureEntryPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Holds a pointer to a `ProcedureEntry_`
!
! Use this type to build arrays of pointers to `ProcedureEntry_`.
! The pointer is null at first.

TYPE :: ProcedureEntryPointer_
  TYPE(ProcedureEntry_), POINTER :: ptr => NULL()
  !! pointer to a `ProcedureEntry_`, null by default
END TYPE ProcedureEntryPointer_

!----------------------------------------------------------------------------
!                                                              ProcedureData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Holds the data of one procedure interface
!
! This type stores one procedure interface read from an easifem module.
! It writes the markdown documentation of the procedure.
!
! It keeps these data:
!
! - the kind of the procedure: subroutine, function, abstract, generic;
! - the name, the generic name and the code of the interface;
! - the markdown text written before the interface;
! - one pointer per argument of the procedure.
!
! The components are private. Use the `Set*` bindings to fill them.
! Call `AllocateArgs` before you set the argument pointers.

TYPE :: ProcedureData_
  PRIVATE
  LOGICAL(LGT) :: isSubroutine = .FALSE.
  !! true if the procedure is a subroutine
  LOGICAL(LGT) :: isFunction = .FALSE.
  !! true if the procedure is a function
  LOGICAL(LGT) :: isAbstract = .FALSE.
  !! true if the procedure is an abstract interface
  LOGICAL(LGT) :: isModuleProcedure = .FALSE.
  !! true if the interface is a generic one that lists module procedures
  LOGICAL(LGT) :: isGeneric = .FALSE.
  !! true if the procedure is a generic interface
  TYPE(String) :: code
  !! code of the procedure interface
  TYPE(String) :: name
  !! name of the procedure, for example `obj_Initiate`
  TYPE(String) :: genericName
  !! generic name of the procedure
  TYPE(MarkdownData_) :: md
  !! markdown text written in the comments before the interface
  TYPE(ProcedureEntryPointer_), ALLOCATABLE :: args(:)
  !! pointers to the arguments of the procedure, unallocated by default

CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the object
  PROCEDURE, PUBLIC, PASS(obj) :: GenerateMarkdownDocs => &
    obj_GenerateMarkdownDocs
  !! Generate the markdown documentation file
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  !! Get the name of the procedure
  PROCEDURE, PUBLIC, PASS(obj) :: SetArgPointer => obj_SetArgPointer
  !! Set the pointer to one argument entry by index
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsSubroutine => obj_SetIsSubroutine
  !! Set the `isSubroutine` flag
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsFunction => obj_SetIsFunction
  !! Set the `isFunction` flag
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsAbstract => obj_SetIsAbstract
  !! Set the `isAbstract` flag
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsGeneric => obj_SetIsGeneric
  !! Set the `isGeneric` flag
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  !! Set the name of the procedure
  PROCEDURE, PUBLIC, PASS(obj) :: SetMd => obj_SetMd
  !! Set the markdown data
  PROCEDURE, PUBLIC, PASS(obj) :: AllocateArgs => obj_AllocateArgs
  !! Allocate the argument list
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Reset the object and free or nullify the argument entries
  PROCEDURE, PUBLIC, PASS(obj) :: ParseLine1 => obj_ParseLine1
  !! Parse the first line of the interface
  PROCEDURE, PUBLIC, PASS(obj) :: ParseLine2 => obj_ParseLine2
  !! Parse the second line of the interface
  PROCEDURE, PUBLIC, PASS(obj) :: ParseLine3 => obj_ParseLine3
  !! Parse the second last line of the interface
  PROCEDURE, PUBLIC, PASS(obj) :: ParseLine4 => obj_ParseLine4
  !! Parse the last line of the interface
  PROCEDURE, PUBLIC, PASS(obj) :: GetIsModuleProcedure => &
    obj_GetIsModuleProcedure
  !! Get the `isModuleProcedure` flag
END TYPE ProcedureData_

!----------------------------------------------------------------------------
!                                                       ProcedureDataPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Holds a pointer to a `ProcedureData_`
!
! Use this type to build arrays of pointers to `ProcedureData_`.
! The pointer is null at first.

TYPE :: ProcedureDataPointer_
  TYPE(ProcedureData_), POINTER :: ptr => NULL()
  !! pointer to a `ProcedureData_`, null by default
END TYPE ProcedureDataPointer_

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Display the content of ProcedureData_
!
! Writes the content of `obj` after the message `msg`.
! It shows the name, the flags, the markdown data and the code.
! It also shows each argument entry, if `ALLOCATED(obj%args)` is true.
!
! If you pass `unitNo`, the output goes to that unit.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output
    !! if absent, `Display` uses its default unit
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                       GenerateMarkdownDocs@MarkdownMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-04
! summary: Generate markdown docs for data stored inside ProcedureData_
!
! Writes a markdown file for the procedure. The file name is
! `<name>.md`, where `<name>` is the name of the procedure.
! It replaces an existing file with that name.
!
! The file holds these parts:
!
! 1. The frontmatter of `obj%md`.
! 2. The content of `obj%md`. If it is empty, the routine writes a
!    level 1 heading with the name of the procedure instead.
! 3. If `ALLOCATED(obj%args)` is true, an `Interface` heading followed
!    by the code of the procedure in a `fortran` code fence.
!
! The file is closed when the routine returns, so the caller can read
! it at once.
!
! @note
! The name of the procedure must not be empty. Debug builds check it
! before the file is made.
! @endnote
!
! Changes:
!
! - 2026-12-14: the file is closed before return, and the name check
!   runs before the file name is built.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/GenerateMarkdownDocs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GenerateMarkdownDocs(obj)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data to write
  END SUBROUTINE obj_GenerateMarkdownDocs
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Get the name of the procedure
!
! Returns the name stored in `obj`, for example `obj_Initiate`.
!
! Returns:
!   ans : TYPE(String) - name of the procedure
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetName_test_1.F90)
!   sets a name and reads it back
!
! See also: [[obj_SetName]]

INTERFACE
  MODULE FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(ProcedureData_), INTENT(IN) :: obj
    !! procedure data
    TYPE(String) :: ans
    !! name of the procedure
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetArgPointer@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set a pointer to an argument entry
!
! Makes `obj%args(indx)` point to `val`.
! It also appends the name and the doc of `val` to the code of `obj`.
! Each one starts on a new line.
!
! @note
! Call `AllocateArgs` first. The index `indx` must be in the range
! 1 to `SIZE(obj%args)`. The entry `obj%args(indx)` must not be
! pointing to another entry already. Debug builds check these three
! rules.
! @endnote
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetArgPointer_test_1.F90)
!
! See also: [[obj_AllocateArgs]]

INTERFACE
  MODULE SUBROUTINE obj_SetArgPointer(obj, indx, val)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    INTEGER(I4B), INTENT(IN) :: indx
    !! position in `obj%args`, `1 <= indx <= SIZE(obj%args)`
    TYPE(ProcedureEntry_), TARGET, INTENT(IN) :: val
    !! entry that `obj%args(indx)` points to
  END SUBROUTINE obj_SetArgPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the name of a ProcedureEntry_
!
! Stores `val` as the name of `obj`.
! It removes the blanks at the start and at the end of `val`.
! It does not change `val` itself.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetName_test_1.F90)
!
! See also: [[ProcedureEntry_SetDoc]]

INTERFACE
  MODULE SUBROUTINE ProcedureEntry_SetName(obj, val)
    CLASS(ProcedureEntry_), INTENT(INOUT) :: obj
    !! procedure entry
    TYPE(String), TARGET, INTENT(IN) :: val
    !! name, for example a line of an argument declaration
  END SUBROUTINE ProcedureEntry_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetDoc@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the doc of a ProcedureEntry_
!
! Stores `val` as the doc of `obj`.
! It removes the blanks at the start and at the end of `val`.
! It does not change `val` itself.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetDoc_test_1.F90)
!
! See also: [[ProcedureEntry_SetName]]

INTERFACE
  MODULE SUBROUTINE ProcedureEntry_SetDoc(obj, val)
    CLASS(ProcedureEntry_), INTENT(INOUT) :: obj
    !! procedure entry
    TYPE(String), TARGET, INTENT(IN) :: val
    !! doc text, for example the `!!` comment of an argument
  END SUBROUTINE ProcedureEntry_SetDoc
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetIsSubroutine@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the isSubroutine flag of ProcedureData_
!
! Sets the flag `isSubroutine` of `obj` to `val`.
! The flag is true when the procedure is a subroutine.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetIsSubroutine_test_1.F90)
!
! See also: [[obj_SetIsFunction]]

INTERFACE
  MODULE SUBROUTINE obj_SetIsSubroutine(obj, val)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    LOGICAL(LGT), INTENT(IN) :: val
    !! new value of `isSubroutine`
  END SUBROUTINE obj_SetIsSubroutine
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetIsFunction@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the isFunction flag of ProcedureData_
!
! Sets the flag `isFunction` of `obj` to `val`.
! The flag is true when the procedure is a function.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetIsFunction_test_1.F90)
!
! See also: [[obj_SetIsSubroutine]]

INTERFACE
  MODULE SUBROUTINE obj_SetIsFunction(obj, val)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    LOGICAL(LGT), INTENT(IN) :: val
    !! new value of `isFunction`
  END SUBROUTINE obj_SetIsFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetIsAbstract@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the isAbstract flag of ProcedureData_
!
! Sets the flag `isAbstract` of `obj` to `val`.
! The flag is true when the procedure is an abstract interface.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetIsAbstract_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetIsAbstract(obj, val)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    LOGICAL(LGT), INTENT(IN) :: val
    !! new value of `isAbstract`
  END SUBROUTINE obj_SetIsAbstract
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetIsGeneric@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the isGeneric flag of ProcedureData_
!
! Sets the flag `isGeneric` of `obj` to `val`.
! The flag is true when the procedure is a generic interface.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetIsGeneric_test_1.F90)
!
! See also: [[obj_SetIsAbstract]]

INTERFACE
  MODULE SUBROUTINE obj_SetIsGeneric(obj, val)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    LOGICAL(LGT), INTENT(IN) :: val
    !! new value of `isGeneric`
  END SUBROUTINE obj_SetIsGeneric
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the name of a ProcedureData_
!
! Stores `val` as the name of `obj`.
! It removes the blanks at the start and at the end of `val`.
! It does not change `val` itself.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetName_test_1.F90)
!
! See also: [[obj_GetName]]

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, val)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    TYPE(String), INTENT(IN) :: val
    !! name of the procedure, for example `obj_Initiate`
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                           SetMd@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the markdown data of a ProcedureData_
!
! Copies `val` into the component `obj%md`.
! That component holds the comments written before the procedure.
! Later changes to `val` do not change `obj%md`.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/SetMd_test_1.F90)
!
! See also: [[obj_GenerateMarkdownDocs]]

INTERFACE
  MODULE SUBROUTINE obj_SetMd(obj, val)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    TYPE(MarkdownData_), INTENT(IN) :: val
    !! markdown data to copy
  END SUBROUTINE obj_SetMd
END INTERFACE

!----------------------------------------------------------------------------
!                                            AllocateArgs@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Allocate the argument list of ProcedureData_
!
! Allocates `obj%args` with `tsize` entries.
! Every entry points to nothing at first.
! Use [[obj_SetArgPointer]] to set the entries.
!
! @note
! Call it once: a second call finds `obj%args` allocated.
! Debug builds raise an error in that case.
! Call [[obj_Deallocate]] before you allocate again.
! @endnote
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/AllocateArgs_test_1.F90)
!
! See also: [[obj_SetArgPointer]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateArgs(obj, tsize)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    INTEGER(I4B), INTENT(IN) :: tsize
    !! number of arguments, `tsize >= 0`
  END SUBROUTINE obj_AllocateArgs
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Reset ProcedureData_ and release its argument entries
!
! Resets `obj` to the state of a new object.
! It sets the flags to false and empties the code, the name, the
! generic name and the markdown data.
! It deallocates `obj%args`, so you can call [[obj_AllocateArgs]] again.
!
! `ProcedureData_` does not always own its argument entries.
! [[obj_SetArgPointer]] only points `obj%args(indx)` to an entry.
! The caller decides who owns it:
!
! - If the entries were made with `ALLOCATE` and handed over to `obj`,
!   pass `isOwner=.TRUE.`. Then each entry is deallocated.
! - Otherwise, omit `isOwner` or pass `.FALSE.`. Then each pointer is
!   only nullified, and the entries stay with the caller.
!
! @note
! With `isOwner=.TRUE.`, every associated entry must come from
! `ALLOCATE`. An entry that is a `TARGET` variable cannot be
! deallocated.
! @endnote
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/Deallocate_test_1.F90)
!
! See also: [[obj_AllocateArgs]], [[obj_SetArgPointer]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj, isOwner)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOwner
    !! if true, deallocate the argument entries; default false
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                               ParseLine1@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-11
! summary: Parse the first line of procedure interface
!
! Reads the first line of a procedure interface.
! It stores the line as the code of `obj`, replacing the old code.
! It sets the flags `isAbstract` and `isGeneric`.
! For a generic interface, it also stores the generic name.
!
! These are the accepted lines:
!
! - `INTERFACE` gives `isGeneric` false and `isAbstract` false.
! - `INTERFACE Initiate` gives `isGeneric` true and `isAbstract` false.
!   The generic name is `Initiate`.
! - `ABSTRACT INTERFACE` gives `isAbstract` true and `isGeneric` false.
!
! A trailing comment, such as `INTERFACE ! comment`, is ignored.
! If the interface is not generic, the generic name is empty.
!
! Changes:
!
! - 2026-12-14: an abstract interface is no longer marked generic, and a
!   trailing comment is no longer read as the generic name.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/ParseLine1_test_1.F90)
!
! See also: [[obj_ParseLine2]]

INTERFACE
  MODULE SUBROUTINE obj_ParseLine1(obj, aline)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    TYPE(String), INTENT(IN) :: aline
    !! first line of the interface, for example `INTERFACE Initiate`
  END SUBROUTINE obj_ParseLine1
END INTERFACE

!----------------------------------------------------------------------------
!                                               ParseLine2@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-11
! summary: Parse the second line of procedure interface
!
! Reads the second line of a procedure interface.
! It appends the line to the code of `obj`.
! It sets the flags `isSubroutine`, `isFunction` and `isModuleProcedure`.
! It also sets the name of the procedure.
!
! The kind of the line decides the result:
!
! - `MODULE PROCEDURE METHOD_NAME` sets `isModuleProcedure`.
!   The name is `METHOD_NAME`.
! - `MODULE SUBROUTINE METHOD_NAME(...)` sets `isSubroutine`.
!   The name is the text between `SUBROUTINE` and the first `(`.
! - `MODULE FUNCTION METHOD_NAME(...)` sets `isFunction`.
!   The name is the text between `FUNCTION` and the first `(`.
! - `SUBROUTINE METHOD_NAME(...)` sets `isSubroutine`.
!   This line belongs to an abstract interface.
! - `FUNCTION METHOD_NAME(...)` sets `isFunction`.
!   This line belongs to an abstract interface.
!
! The flag `isGeneric` is not changed. [[obj_ParseLine1]] sets it.
!
! @note
! Call [[obj_ParseLine1]] first. If the line does not start with
! `MODULE`, debug builds check that `isAbstract` is true.
! @endnote
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/ParseLine2_test_1.F90)
!
! See also: [[obj_ParseLine3]]

INTERFACE
  MODULE SUBROUTINE obj_ParseLine2(obj, aline)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    TYPE(String), INTENT(IN) :: aline
    !! second line of the interface, for example
    !! `MODULE SUBROUTINE obj_Foo(obj)`
  END SUBROUTINE obj_ParseLine2
END INTERFACE

!----------------------------------------------------------------------------
!                                               ParseLine3@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-11
! summary: Parse the second last line of procedure interface
!
! Reads the second last line of a procedure interface.
! This line is `END SUBROUTINE` or `END FUNCTION`.
! The routine appends the line to the code of `obj`.
!
! In debug builds, it checks that the line starts with `END`.
! It also checks that the line matches the kind of the procedure.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/ParseLine3_test_1.F90)
!
! See also: [[obj_ParseLine4]]

INTERFACE
  MODULE SUBROUTINE obj_ParseLine3(obj, aline)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    TYPE(String), INTENT(IN) :: aline
    !! second last line, for example `END SUBROUTINE obj_Foo`
  END SUBROUTINE obj_ParseLine3
END INTERFACE

!----------------------------------------------------------------------------
!                                               ParseLine4@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-11
! summary: Parse the last line of procedure interface
!
! Reads the last line of a procedure interface, which is `END INTERFACE`.
! The routine appends the line to the code of `obj`.
!
! In debug builds, it checks that the line starts with `END INTERFACE`.
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/ParseLine4_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ParseLine4(obj, aline)
    CLASS(ProcedureData_), INTENT(INOUT) :: obj
    !! procedure data
    TYPE(String), INTENT(IN) :: aline
    !! last line, `END INTERFACE`
  END SUBROUTINE obj_ParseLine4
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetIsModuleProcedure@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-11
! summary: Get the isModuleProcedure flag of ProcedureData_
!
! Returns the flag `isModuleProcedure` of `obj`.
! The flag is true when the second line of the interface is a
! `MODULE PROCEDURE` line. [[obj_ParseLine2]] sets it.
!
! Returns:
!   ans : LOGICAL(LGT) - value of `isModuleProcedure`
!
! Examples
!
! - [test 1](|classes|ProcedureData/examples/ParseLine2_test_1.F90)
!
! See also: [[obj_ParseLine2]]

INTERFACE
  MODULE FUNCTION obj_GetIsModuleProcedure(obj) RESULT(ans)
    CLASS(ProcedureData_), INTENT(IN) :: obj
    !! procedure data
    LOGICAL(LGT) :: ans
    !! true if the procedure is a `MODULE PROCEDURE` line
  END FUNCTION obj_GetIsModuleProcedure
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ProcedureData_Class

