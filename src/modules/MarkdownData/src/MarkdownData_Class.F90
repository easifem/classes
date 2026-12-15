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

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: This module contains data structure and methods for dealing
!          with markdown data

MODULE MarkdownData_Class
USE String_Class, ONLY: String
USE GlobalData, ONLY: I4B, DFP, LGT
IMPLICIT NONE

PRIVATE
PUBLIC :: MarkdownData_

!----------------------------------------------------------------------------
!                                                             MarkdownData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Holds the frontmatter and the content of a markdown file
!
! `MarkdownData_` stores a markdown file in two parts.
! The frontmatter is the YAML block at the top of the file.
! The content is the markdown text that follows it.
! Both parts are `String` values.
! The library uses this type to generate its documentation.
!
! Create an object with `Initiate`.
! Read the parts with `GetFrontmatter` and `GetContent`.

TYPE :: MarkdownData_
  PRIVATE
  TYPE(String) :: frontmatter
  !! YAML frontmatter of the markdown file
  TYPE(String) :: content
  !! markdown text that follows the frontmatter
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the frontmatter and the content
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Sets the frontmatter and the content from arguments
  PROCEDURE, PUBLIC, PASS(obj) :: GetFrontmatter => obj_GetFrontmatter
  !! Returns the frontmatter
  PROCEDURE, PUBLIC, PASS(obj) :: GetContent => obj_GetContent
  !! Returns the content
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copies another `MarkdownData_` into this one
END TYPE MarkdownData_

!----------------------------------------------------------------------------
!                                                       MarkdownDataPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Holds a pointer to a `MarkdownData_` object
!
! Use this type to build arrays of pointers to `MarkdownData_` objects.
! By default, the pointer points to nothing.

TYPE :: MarkdownDataPointer_
  TYPE(MarkdownData_), POINTER :: ptr => NULL()
  !! pointer to a `MarkdownData_` object
END TYPE MarkdownDataPointer_

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-03
! summary: Displays the frontmatter and the content
!
! First it prints `msg`.
! Then it prints the frontmatter and the content, each with a label.
!
! Changes:
!   - 2026-12-15: `obj` is now `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|MarkdownData/examples/Display_test_1.F90)
! - [test 2](|classes|MarkdownData/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(MarkdownData_), INTENT(IN) :: obj
    !! the markdown data to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output; default is the standard output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-04
! summary: Sets the frontmatter and the content from arguments
!
! This routine stores `frontmatter` and `content` in `obj`.
! It removes leading and trailing blanks from both strings first.
!
! Examples
!
! - [test 1](|classes|MarkdownData/examples/Initiate_test_1.F90)
!
! See also: [[MarkdownData_:Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, frontmatter, content)
    CLASS(MarkdownData_), INTENT(INOUT) :: obj
    !! the markdown data to set
    TYPE(String), INTENT(IN) :: frontmatter
    !! frontmatter of the markdown file, in YAML format
    TYPE(String), INTENT(IN) :: content
    !! markdown text that follows the frontmatter
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetFrontMatter@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Returns the frontmatter
!
! Returns:
!   ans : TYPE(String) - a copy of the frontmatter
!
! Examples
!
! - [test 1](|classes|MarkdownData/examples/GetFrontmatter_test_1.F90)
!
! See also: [[MarkdownData_:GetContent]]

INTERFACE
  MODULE FUNCTION obj_GetFrontmatter(obj) RESULT(ans)
    CLASS(MarkdownData_), INTENT(IN) :: obj
    !! the markdown data
    TYPE(String) :: ans
    !! the frontmatter
  END FUNCTION obj_GetFrontmatter
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetContent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Returns the content
!
! Returns:
!   ans : TYPE(String) - a copy of the content
!
! Examples
!
! - [test 1](|classes|MarkdownData/examples/GetContent_test_1.F90)
!
! See also: [[MarkdownData_:GetFrontmatter]]

INTERFACE
  MODULE FUNCTION obj_GetContent(obj) RESULT(ans)
    CLASS(MarkdownData_), INTENT(IN) :: obj
    !! the markdown data
    TYPE(String) :: ans
    !! the content
  END FUNCTION obj_GetContent
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Copy@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-10
! summary: Copies the data of another `MarkdownData_` into `obj`
!
! This routine replaces the frontmatter and the content of `obj` with
! those of `obj2`.
! `obj` and `obj2` can be the same object; then `obj` does not change.
!
! Changes:
!   - 2026-12-15: Copies the data directly, without calling `Initiate`
!
! Examples
!
! - [test 1](|classes|MarkdownData/examples/Copy_test_1.F90)
! - [test 2](|classes|MarkdownData/examples/Copy_test_2.F90)
!
! See also: [[MarkdownData_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(MarkdownData_), INTENT(INOUT) :: obj
    !! the object that receives the data
    CLASS(MarkdownData_), INTENT(IN) :: obj2
    !! the object to copy from
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MarkdownData_Class
