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
! date: 2026-01-31
! summary: Extended TxtFile to handle MarkdownFiles

MODULE MarkdownFile_Class
USE GlobalData, ONLY: DFP, I4B, LGT
USE TxtFile_Class, ONLY: TxtFile_
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
USE BaseType, ONLY: fileopt => TypeFileOpt

IMPLICIT NONE

PRIVATE
PUBLIC :: MarkdownFile_

!----------------------------------------------------------------------------
!                                                              MarkdownFile_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-31
! summary: Text file type with methods to write Markdown
!
! `MarkdownFile_` extends [[TxtFile_]]. It adds methods that write
! Markdown elements: frontmatter, headings, code fences and lists.
! All other file operations come from the parent type.
!
! Each method writes its element with the inherited `WRITE` method.

TYPE, EXTENDS(TxtFile_) :: MarkdownFile_
  PRIVATE
  CHARACTER(3) :: frontmatterSep = "---"
  !! separator that encloses the frontmatter

CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: WriteFrontmatter => obj_WriteFrontmatter
  !! Write frontmatter to markdown file
  PROCEDURE, PUBLIC, PASS(obj) :: WriteH1 => obj_WriteH1
  !! Write h1 heading
  PROCEDURE, PUBLIC, PASS(obj) :: WriteH2 => obj_WriteH2
  !! Write h2 heading
  PROCEDURE, PUBLIC, PASS(obj) :: StartCodeFence => obj_StartCodeFence
  !! Write the start of code fence
  PROCEDURE, PUBLIC, PASS(obj) :: EndCodeFence => obj_EndCodeFence
  !! Write the end of code fence
  PROCEDURE, PUBLIC, PASS(obj) :: WriteList => obj_WriteList
  !! write a list entry
  PROCEDURE, PUBLIC, PASS(obj) :: WriteSublist => obj_WriteSublist
  !! write a sublist entry
END TYPE MarkdownFile_

!----------------------------------------------------------------------------
!                                              WriteFrontmatter@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Writes the frontmatter block to a Markdown file
!
! Writes the frontmatter `val` to the file, between two `---` lines.
! If `val` is empty or blank, the method writes nothing.
!
! The first and the last line of `val` can be `---` separators.
! The method does not repeat them, and it adds the missing ones.
! It ignores blanks and empty lines around these separators.
! It also drops blanks and empty lines at the end of `val`.
!
! @note
! `val` must not hold the text of the page. Write that text with the
! other methods.
! @endnote
!
! Changes:
!   - 2026-12-15: Always writes both the opening and the closing `---`
!
! Examples
!
! - [test 1](|classes|MarkdownFile/examples/WriteFrontmatter_test_1.F90)
! - [test 2](|classes|MarkdownFile/examples/WriteFrontmatter_test_2.F90)
!   with missing separators and blanks around them
!
! See also: [[MarkdownFile_:WriteH1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteFrontmatter(obj, val)
    CLASS(MarkdownFile_), INTENT(INOUT) :: obj
    !! markdown file
    TYPE(String), INTENT(IN) :: val
    !! frontmatter text, with or without the `---` separators
  END SUBROUTINE obj_WriteFrontmatter
END INTERFACE

!----------------------------------------------------------------------------
!                                                       WriteH1@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Writes a level 1 heading to a Markdown file
!
! Writes the line `# val` to the file.
! The method also writes a blank line before and after the heading.
!
! Examples
!
! - [test 1](|classes|MarkdownFile/examples/WriteH1_test_1.F90)
!
! See also: [[MarkdownFile_:WriteH2]]

INTERFACE
  MODULE SUBROUTINE obj_WriteH1(obj, val)
    CLASS(MarkdownFile_), INTENT(INOUT) :: obj
    !! markdown file
    TYPE(String), INTENT(IN) :: val
    !! heading text, without the leading `#`
  END SUBROUTINE obj_WriteH1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       WriteH2@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Writes a level 2 heading to a Markdown file
!
! Writes the line `## val` to the file.
! The method also writes a blank line before and after the heading.
!
! Examples
!
! - [test 1](|classes|MarkdownFile/examples/WriteH2_test_1.F90)
!
! See also: [[MarkdownFile_:WriteH1]]

INTERFACE
  MODULE SUBROUTINE obj_WriteH2(obj, val)
    CLASS(MarkdownFile_), INTENT(INOUT) :: obj
    !! markdown file
    TYPE(String), INTENT(IN) :: val
    !! heading text, without the leading `##`
  END SUBROUTINE obj_WriteH2
END INTERFACE

!----------------------------------------------------------------------------
!                                                StartCodeFence@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Writes the opening line of a fenced code block
!
! Writes a blank line, then the line "```lang" that opens a code block.
! Close the block with [[MarkdownFile_:EndCodeFence]].
!
! Examples
!
! - [test 1](|classes|MarkdownFile/examples/StartCodeFence_test_1.F90)
!
! See also: [[MarkdownFile_:EndCodeFence]]

INTERFACE
  MODULE SUBROUTINE obj_StartCodeFence(obj, lang)
    CLASS(MarkdownFile_), INTENT(INOUT) :: obj
    !! markdown file
    CHARACTER(*), INTENT(IN) :: lang
    !! language name written after the opening fence, such as `fortran`
  END SUBROUTINE obj_StartCodeFence
END INTERFACE

!----------------------------------------------------------------------------
!                                                  EndCodeFence@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Writes the closing line of a fenced code block
!
! Writes the line "```" that closes a code block, then a blank line.
!
! Examples
!
! - [test 1](|classes|MarkdownFile/examples/EndCodeFence_test_1.F90)
!
! See also: [[MarkdownFile_:StartCodeFence]]

INTERFACE
  MODULE SUBROUTINE obj_EndCodeFence(obj)
    CLASS(MarkdownFile_), INTENT(INOUT) :: obj
    !! markdown file
  END SUBROUTINE obj_EndCodeFence
END INTERFACE

!----------------------------------------------------------------------------
!                                                     WriteList@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Writes a list item to a Markdown file
!
! Writes the line `- val` to the file.
! If `val` is empty, the method writes nothing.
!
! Examples
!
! - [test 1](|classes|MarkdownFile/examples/WriteList_test_1.F90)
!
! See also: [[MarkdownFile_:WriteSublist]]

INTERFACE
  MODULE SUBROUTINE obj_WriteList(obj, val)
    CLASS(MarkdownFile_), INTENT(INOUT) :: obj
    !! markdown file
    TYPE(String), INTENT(IN) :: val
    !! text of the list item
  END SUBROUTINE obj_WriteList
END INTERFACE

!----------------------------------------------------------------------------
!                                                  WriteSublist@WriteMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-09
! summary: Writes a nested list item to a Markdown file
!
! Writes the line `  - val` to the file, indented by two spaces.
! If `val` is empty, the method writes nothing.
!
! Examples
!
! - [test 1](|classes|MarkdownFile/examples/WriteSublist_test_1.F90)
!
! See also: [[MarkdownFile_:WriteList]]

INTERFACE
  MODULE SUBROUTINE obj_WriteSublist(obj, val)
    CLASS(MarkdownFile_), INTENT(INOUT) :: obj
    !! markdown file
    TYPE(String), INTENT(IN) :: val
    !! text of the nested list item
  END SUBROUTINE obj_WriteSublist
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MarkdownFile_Class
