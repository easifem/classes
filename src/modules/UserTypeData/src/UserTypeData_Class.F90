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
! summary: Data of a user defined type, for generating docs
!
! This module defines `UserTypeData_`. It keeps the data of one user
! defined type, such as its name, fields and methods.
!
! `FortranModuleFile_` uses it. That class reads easifem module files
! and writes markdown docs from them.
!
! The module also defines `UserTypeEntry_`, which keeps a single field
! or method, and pointer types for both.

MODULE UserTypeData_Class
USE String_Class, ONLY: String
USE GlobalData, ONLY: I4B, DFP, LGT
USE MarkdownData_Class, ONLY: MarkdownData_
IMPLICIT NONE

PRIVATE
PUBLIC :: UserTypeData_
PUBLIC :: UserTypeEntry_
PUBLIC :: UserTypeEntryPointer_
PUBLIC :: UserTypeDataPointer_

!----------------------------------------------------------------------------
!                                                             UserTypeEntry_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: A single field or method of a user type
!
! `UserTypeEntry_` keeps one entry of a user defined type.
! The entry can be a field or a method.
! It holds the name and the documentation text of the entry.
!
! Use `SetName` and `SetDoc` to fill it.
! Its components are private.

TYPE :: UserTypeEntry_
  PRIVATE
  TYPE(String) :: name
  !! name of the entry
  TYPE(String) :: doc
  !! documentation text of the entry
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => UserTypeEntry_SetName
  !! Set the name in UserTypeEntry
  PROCEDURE, PUBLIC, PASS(obj) :: SetDoc => UserTypeEntry_SetDoc
  !! Set the doc in UserTypeEntry
END TYPE UserTypeEntry_

!----------------------------------------------------------------------------
!                                                      UserTypeEntryPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Pointer to a `UserTypeEntry_`
!
! `UserTypeEntryPointer_` wraps a pointer to a `UserTypeEntry_`.
! Fortran has no arrays of pointers, so `UserTypeData_` keeps its
! fields and methods as arrays of this type.
! The pointer points to nothing at first.

TYPE :: UserTypeEntryPointer_
  TYPE(UserTypeEntry_), POINTER :: ptr => NULL()
  !! pointer to a `UserTypeEntry_`
END TYPE UserTypeEntryPointer_

!----------------------------------------------------------------------------
!                                                              UserTypeData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Data of one user defined type, used to write its docs
!
! `UserTypeData_` keeps the data that documents one user defined type
! of an easifem module. This covers the name, the declaration line,
! the code, the markdown text, the fields and the methods.
!
! The fields and methods are arrays of `UserTypeEntryPointer_`.
! The type does not own the entries. Allocate the arrays first, then
! point each element to an entry.
!
! Its components are private.

TYPE :: UserTypeData_
  PRIVATE
  LOGICAL(LGT) :: isChild = .FALSE.
  !! true when the user type extends another type
  LOGICAL(LGT) :: isAbstract = .FALSE.
  !! true when the user type is abstract
  TYPE(String) :: headerLine
  !! type declaration line, for example `TYPE :: UserTypeData_`
  TYPE(String) :: code
  !! source code of the user type
  TYPE(String) :: name
  !! name of the user type, for example `UserTypeData_`
  TYPE(MarkdownData_) :: md
  !! markdown data of the docs
  TYPE(UserTypeEntryPointer_), ALLOCATABLE :: fields(:)
  !! pointers to the fields of the user type
  TYPE(UserTypeEntryPointer_), ALLOCATABLE :: methods(:)
  !! pointers to the methods of the user type

CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! display the content of `UserTypeData_`
  PROCEDURE, PUBLIC, PASS(obj) :: GenerateMarkdownDocs => &
    obj_GenerateMarkdownDocs
  !! Generate markdown documentation files
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  !! Get the name of UserType
  PROCEDURE, PUBLIC, PASS(obj) :: SetHeaderLine => obj_SetHeaderLine
  !! Set the header line
  PROCEDURE, PUBLIC, PASS(obj) :: SetFieldPointer => obj_SetFieldPointer
  !! Set a specific pointer to fields by specifying index and value
  PROCEDURE, PUBLIC, PASS(obj) :: SetMethodPointer => obj_SetMethodPointer
  !! Set a specific pointer to Methods by specifying index and value
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsChild => obj_SetIsChild
  !! Set the value of `isChild`
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsAbstract => obj_SetIsAbstract
  !! Set the value of `isAbstract`
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  !! Set the value of name
  PROCEDURE, PUBLIC, PASS(obj) :: SetMd => obj_SetMd
  !! Set the value of Md
  PROCEDURE, PUBLIC, PASS(obj) :: AllocateFields => obj_AllocateFields
  !! allocate the fields
  PROCEDURE, PUBLIC, PASS(obj) :: AllocateMethods => obj_AllocateMethods
  !! allocate the Methods
  PROCEDURE, PUBLIC, PASS(obj) :: ParseLine1 => obj_ParseLine1
  !! Read first line of UserType
  PROCEDURE, PUBLIC, PASS(obj) :: ParseLine2 => obj_ParseLine2
  !! Read last line of UserType
END TYPE UserTypeData_

!----------------------------------------------------------------------------
!                                                       UserTypeDataPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Pointer to a `UserTypeData_`
!
! `UserTypeDataPointer_` wraps a pointer to a `UserTypeData_`.
! Use it to keep a list of user types, as `FortranModuleFile_` does.
! The pointer points to nothing at first.

TYPE :: UserTypeDataPointer_
  TYPE(UserTypeData_), POINTER :: ptr => NULL()
  !! pointer to a `UserTypeData_`
END TYPE UserTypeDataPointer_

!----------------------------------------------------------------------------
!                                                    Display@UserTypeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Display the content of UserTypeData_
!
! Prints `msg`, the name, `isChild` and `isAbstract` of `obj`.
! Then it prints the header line, the code, and the frontmatter and
! content of the markdown data.
! It then reports whether `fields` and `methods` exist.
! For each existing array, it prints the size and the state of every
! pointer. It also prints each entry that a pointer targets.
!
! Changes:
!
! - 2026-12-14: `obj` is `INTENT(IN)`; prints the header line, the
!   code and the markdown data (issue #767).
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/Display_test_1.F90)
! - [test 2](|classes|UserTypeData/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(UserTypeData_), INTENT(IN) :: obj
    !! user defined data type
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output file
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                      GenerateMarkdownDocs@UserTypesMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-04
! summary: Generate markdown docs for data stored inside UserTypeData_
!
! Writes a markdown file named after `obj%name`, with the extension
! `.md`, in the current directory. It replaces an existing file.
!
! 1. Write the frontmatter of `obj%md`.
! 2. Write the content of `obj%md`. If it is empty, write the name as a
!    level 1 heading.
! 3. If `fields` exists, write a "Fields" section. It holds a
!    Fortran code block with the header line, each entry that has a
!    target and the closing `END TYPE` line.
! 4. If `methods` exists, write a "Methods" section in the same way.
! 5. Close the file.
!
! Changes:
!
! - 2026-12-14: closes the file before it returns (issue #766).
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/GenerateMarkdownDocs_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GenerateMarkdownDocs(obj)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
  END SUBROUTINE obj_GenerateMarkdownDocs
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Get name of UserType
!
! Returns the name of the user defined data type.
!
! Returns:
!   ans : String - the name stored in `obj`
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/GetName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(UserTypeData_), INTENT(IN) :: obj
    !! user defined data type
    TYPE(String) :: ans
    !! name of the data type
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetHeaderLine@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the header line of the user type
!
! Sets `obj%headerLine` to `val`.
! It removes the leading and trailing spaces of `val` first.
! [[UserTypeData_:ParseLine1]] calls this routine.
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetHeaderLine_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetHeaderLine(obj, val)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    TYPE(String), INTENT(IN) :: val
    !! type declaration line, for example `TYPE :: UserTypeData_`
  END SUBROUTINE obj_SetHeaderLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetFieldPointer@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set a pointer to fields
!
! Points `obj%fields(indx)%ptr` to `val`.
! The entry is not copied, so `val` must outlive `obj`.
!
! @note
! Call `AllocateFields` first. `indx` must lie in `1:SIZE(obj%fields)`.
! In debug builds, the routine raises an error in these cases.
! `fields` does not exist, `indx` is out of range, or the pointer
! already has a target.
! @endnote
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetFieldPointer_test_1.F90)
!
! See also: [[UserTypeData_:AllocateFields]]

INTERFACE
  MODULE SUBROUTINE obj_SetFieldPointer(obj, indx, val)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    INTEGER(I4B), INTENT(IN) :: indx
    !! index in `obj%fields`, between 1 and `SIZE(obj%fields)`
    TYPE(UserTypeEntry_), TARGET, INTENT(IN) :: val
    !! entry that `obj%fields(indx)%ptr` points to
  END SUBROUTINE obj_SetFieldPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetMethodPointer@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set a pointer to methods
!
! Points `obj%methods(indx)%ptr` to `val`.
! The entry is not copied, so `val` must outlive `obj`.
!
! @note
! Call `AllocateMethods` first. `indx` must lie in `1:SIZE(obj%methods)`.
! In debug builds, the routine raises an error in these cases.
! `methods` does not exist, `indx` is out of range, or the pointer
! already has a target.
! @endnote
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetMethodPointer_test_1.F90)
!
! See also: [[UserTypeData_:AllocateMethods]]

INTERFACE
  MODULE SUBROUTINE obj_SetMethodPointer(obj, indx, val)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    INTEGER(I4B), INTENT(IN) :: indx
    !! index in `obj%methods`, between 1 and `SIZE(obj%methods)`
    TYPE(UserTypeEntry_), TARGET, INTENT(IN) :: val
    !! entry that `obj%methods(indx)%ptr` points to
  END SUBROUTINE obj_SetMethodPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the name in UserTypeEntry
!
! Sets the name of the entry to `val`.
! It removes the leading and trailing spaces of `val` first.
!
! Examples
!
! - [test 2](|classes|UserTypeData/examples/SetName_test_2.F90)

INTERFACE
  MODULE SUBROUTINE UserTypeEntry_SetName(obj, val)
    CLASS(UserTypeEntry_), INTENT(INOUT) :: obj
    !! user type entry
    TYPE(String), INTENT(IN) :: val
    !! name of the entry
  END SUBROUTINE UserTypeEntry_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetDoc@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set the doc in UserTypeEntry
!
! Sets the documentation text of the entry to `val`.
! It removes the leading and trailing spaces of `val` first.
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetDoc_test_1.F90)

INTERFACE
  MODULE SUBROUTINE UserTypeEntry_SetDoc(obj, val)
    CLASS(UserTypeEntry_), INTENT(INOUT) :: obj
    !! user type entry
    TYPE(String), INTENT(IN) :: val
    !! documentation text of the entry
  END SUBROUTINE UserTypeEntry_SetDoc
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetIsChild@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set isChild field of UserTypeData
!
! Sets `obj%isChild` to `val`.
! Use `.TRUE.` when the user type extends another type.
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetIsChild_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetIsChild(obj, val)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    LOGICAL(LGT), INTENT(IN) :: val
    !! `.TRUE.` if the user type is a child type
  END SUBROUTINE obj_SetIsChild
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetIsAbstract@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set isAbstract field of UserTypeData
!
! Sets `obj%isAbstract` to `val`.
! Use `.TRUE.` when the user type is abstract.
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetIsAbstract_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetIsAbstract(obj, val)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    LOGICAL(LGT), INTENT(IN) :: val
    !! `.TRUE.` if the user type is abstract
  END SUBROUTINE obj_SetIsAbstract
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set name field of UserTypeData
!
! Sets `obj%name` to `val`.
! It removes the leading and trailing spaces of `val` first.
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetName_test_1.F90)
!
! See also: [[UserTypeData_:GetName]]

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, val)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    TYPE(String), INTENT(IN) :: val
    !! name of the user type
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                           SetMd@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Set md field of UserTypeData
!
! Copies `val` into `obj%md`.
! The markdown data holds the frontmatter and the text of the docs.
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/SetMd_test_1.F90)
!
! See also: [[UserTypeData_:GenerateMarkdownDocs]]

INTERFACE
  MODULE SUBROUTINE obj_SetMd(obj, val)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    TYPE(MarkdownData_), INTENT(IN) :: val
    !! markdown data to copy
  END SUBROUTINE obj_SetMd
END INTERFACE

!----------------------------------------------------------------------------
!                                           AllocateFields@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Allocate the fields of the user type
!
! Allocates `obj%fields` with `tsize` entries.
! Every pointer in the new array points to nothing.
!
! @note
! Call this routine once. In debug builds, the routine raises an
! error if `obj%fields` exists already.
! @endnote
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/AllocateFields_test_1.F90)
!
! See also: [[UserTypeData_:SetFieldPointer]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateFields(obj, tsize)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    INTEGER(I4B), INTENT(IN) :: tsize
    !! total number of fields
  END SUBROUTINE obj_AllocateFields
END INTERFACE

!----------------------------------------------------------------------------
!                                         AllocateMethods@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Allocate the methods of the user type
!
! Allocates `obj%methods` with `tsize` entries.
! Every pointer in the new array points to nothing.
!
! @note
! Call this routine once. In debug builds, the routine raises an
! error if `obj%methods` exists already.
! @endnote
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/AllocateMethods_test_1.F90)
!
! See also: [[UserTypeData_:SetMethodPointer]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateMethods(obj, tsize)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    INTEGER(I4B), INTENT(IN) :: tsize
    !! total number of methods
  END SUBROUTINE obj_AllocateMethods
END INTERFACE

!----------------------------------------------------------------------------
!                                               ParseLine1@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-11
! summary: Parse the first line of a user type
!
! Reads the first line of a user type and fills `obj` from it.
!
! 1. Copy `aline` to `obj%code`.
! 2. Set the header line from `aline` with
!    [[UserTypeData_:SetHeaderLine]].
! 3. Set the name from the text after `::`. If the line has no `::`,
!    the name is the text after `TYPE`.
! 4. Set `obj%isChild` to true if an attribute starts with `EXTENDS`.
! 5. Set `obj%isAbstract` to true if an attribute is `ABSTRACT`.
!
! The attributes are the comma separated words before `::`.
! The keywords can be in any case. A keyword inside a name, such as
! `ABSTRACT` in `ABSTRACTOR_`, is not counted.
!
! Changes:
!
! - 2026-12-14: sets the header line (issue #764).
! - 2026-12-14: keywords in any case, searched only in the
!   attributes; header without `::` (issue #765).
!
! The line can have any of these forms.
!
! ```fortran
! TYPE :: UserTypeData_
! TYPE, EXTENDS(ParentClass_) :: ChildClass_
! TYPE, ABSTRACT :: Class_
! TYPE, ABSTRACT, EXTENDS(AbstractField_) :: AbstractNodeField_
! type, extends(ParentClass_) :: ChildClass_
! TYPE Plain_
! ```
!
! In debug builds, the routine raises an error if `aline` does not
! start with `TYPE`, in any case.
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/ParseLine1_test_1.F90)
! - [test 2](|classes|UserTypeData/examples/ParseLine1_test_2.F90)
! - [test 3](|classes|UserTypeData/examples/ParseLine1_test_3.F90)
!
! See also: [[UserTypeData_:ParseLine2]], [[UserTypeData_:SetName]],
! [[UserTypeData_:SetHeaderLine]]

INTERFACE
  MODULE SUBROUTINE obj_ParseLine1(obj, aline)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    TYPE(String), INTENT(IN) :: aline
    !! first line of the user type, for example `TYPE :: Class_`
  END SUBROUTINE obj_ParseLine1
END INTERFACE

!----------------------------------------------------------------------------
!                                               ParseLine2@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-11
! summary: Parse the last line of a user type
!
! Appends the closing line of the user type to `obj%code`.
! The closing line looks like this.
!
! ```fortran
! END TYPE Class_
! ```
!
! In debug builds, the routine raises an error if `aline` does not
! start with `END TYPE` or `ENDTYPE`, in any case, after the leading
! spaces.
!
! Changes:
!
! - 2026-12-14: the debug check ignores case and accepts `ENDTYPE`
!   (issue #767).
!
! Examples
!
! - [test 1](|classes|UserTypeData/examples/ParseLine2_test_1.F90)
!
! See also: [[UserTypeData_:ParseLine1]]

INTERFACE
  MODULE SUBROUTINE obj_ParseLine2(obj, aline)
    CLASS(UserTypeData_), INTENT(INOUT) :: obj
    !! user defined data type
    TYPE(String), INTENT(IN) :: aline
    !! last line of the user type, for example `END TYPE Class_`
  END SUBROUTINE obj_ParseLine2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE UserTypeData_Class

