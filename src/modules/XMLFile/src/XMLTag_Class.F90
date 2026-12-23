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

MODULE XMLTag_Class
USE GlobalData
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE
PRIVATE

PUBLIC :: XMLTag_
PUBLIC :: XMLTagPointer_
PUBLIC :: ConvertCharArrayToStr
PUBLIC :: ParseTagAttributes

INTEGER(I4B), PUBLIC :: BAD_TAG = -1
  !! Module local constant for indicating a bad tag
INTEGER(I4B), PUBLIC :: START_TAG = 1
  !! Module local constant for indicating the start of a tag
INTEGER(I4B), PUBLIC :: END_TAG = 2
  !! Module local constant for indicating the end of a tag
INTEGER(I4B), PUBLIC :: EMPTY_ELEMENT_TAG = 3
  !! Module local constant for indicating an empty tag
INTEGER(I4B), PUBLIC :: COMMENT_TAG = 4
  !! Module local constant for indicating comment tag
INTEGER(I4B), PUBLIC :: PROCESSING_INST_TAG = 5
  !! Module local constant for indicating ??? tag
INTEGER(I4B), PUBLIC :: DECLARATION_TAG = 6
  !! Module local constant for indicating a declaration tag
  !! the declaration tag comes first in most files.

!----------------------------------------------------------------------------
!                                                                  XMLTag_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: One XML element, with its attributes, content and children.
!
! An `XMLTag_` object holds one element of an XML file. It stores
! the tag name, the attributes and the text content. It also points to
! its parent tag and to its child tags, so a set of tags forms a tree.
!
! Use [[obj_Initiate]] to build a tag and its children from the
! cached characters of a file. Use [[obj_Set]] to fill a tag by hand.
!
! The tag keeps the attributes in the order you add them.
! The names and values of the attributes are strings. `tAttributes` is
! the number of attributes.
!
! @note
! `parent` and `children` are pointers. The tag owns its children and
! frees them in `Deallocate`. It does not own its parent.
! @endnote
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Set_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Initiate_test_2.F90)
!
! See also: [[XMLFile_]]

TYPE :: XMLTag_
  PRIVATE
  TYPE(String), PUBLIC :: name
    !!  name of tag
  TYPE(String), PUBLIC :: content
    !! Content
  TYPE(String), ALLOCATABLE :: attrNames(:)
    !! attribute names
  TYPE(String), ALLOCATABLE :: attrValues(:)
    !! attribute values
  INTEGER(I4B) :: tAttributes = 0
    !! Total number of attributes
  TYPE(XMLTag_), POINTER :: parent => NULL()
    !! parent tag
  TYPE(XMLTag_), POINTER :: children(:) => NULL()
    !! children tag
  INTEGER(I4B) :: indent = 0
    !! number of blanks before the tag when you write it with indent
  LOGICAL(LGT) :: isSelfClosing = .FALSE.
    !! if `.TRUE.`, the tag has the form `<name/>`
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Build the tag and its children from cached text
  PROCEDURE, PUBLIC, PASS(obj) :: Set => obj_Set
  !! Set the parts of the tag that are given
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Write the tag and its children to an open unit
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Free the tag and all its children
  FINAL :: obj_Final
  PROCEDURE, PUBLIC, PASS(obj) :: IsEmpty => obj_IsEmpty
  !! Return `.TRUE.` if the tag has no content and no children
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  !! Set the name of the tag
  PROCEDURE, PUBLIC, PASS(obj) :: HasParent => obj_HasParent
  !! Return `.TRUE.` if the tag has a parent tag
  PROCEDURE, PUBLIC, PASS(obj) :: GetParentPointer => obj_GetParentPointer
  !! Return a pointer to the parent tag
  PROCEDURE, PUBLIC, PASS(obj) :: SetParent => obj_SetParent
  !! Set the parent tag
  PROCEDURE, PUBLIC, PASS(obj) :: HasChildren => obj_HasChildren
  !! Return `.TRUE.` if the tag has child tags
  PROCEDURE, PUBLIC, PASS(obj) :: GetChildrenPointer => obj_GetChildrenPointer
  !! Return a pointer to the child tags
  PROCEDURE, PUBLIC, PASS(obj) :: SetChildren => obj_SetChildren
  !! Set the child tags
  PROCEDURE, PUBLIC, PASS(obj) :: GetAttributes => obj_GetAttributes
  !! Return copies of all attribute names and values
  PROCEDURE, PUBLIC, PASS(obj) :: GetAttributeValue => obj_GetAttributeValue
  !! Return the value of the attribute with a given name
  PROCEDURE, PUBLIC, PASS(obj) :: SetAttribute => obj_SetAttribute
  !! Set one attribute, a name and a value
  PROCEDURE, PUBLIC, PASS(obj) :: SetAttributes => obj_SetAttributes
  !! Set several attributes, names and values
  PROCEDURE, PUBLIC, PASS(obj) :: SetContent => obj_SetContent
  !! Set the text content
  PROCEDURE, PUBLIC, PASS(obj) :: GetContent => obj_GetContent
  !! Return the text content
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Print the tag and its children as XML text
  PROCEDURE, PUBLIC, PASS(obj) :: WRITE => obj_Write
  !! Write the text of the tag to an open unit, as one record
  PROCEDURE, PUBLIC, PASS(obj) :: Stringify => obj_Stringify
  !! Return the text of the tag, without its children
  PROCEDURE, PUBLIC, PASS(obj) :: StartTag => obj_StartTag
  !! Return the start tag as text
  PROCEDURE, PUBLIC, PASS(obj) :: EndTag => obj_EndTag
  !! Return the end tag as text
  PROCEDURE, PUBLIC, PASS(obj) :: SelfClosingTag => obj_SelfClosingTag
  !! Return the self-closing tag as text
END TYPE XMLTag_

TYPE :: XMLTagPointer_
  CLASS(XMLTag_), POINTER :: ptr => NULL()
END TYPE XMLTagPointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Builds an `XMLTag_` object and its children from cached text.
!
! The routine builds the tag found between `tagStart` and `tagEnd`.
! It handles two kinds of tags.
!
! - An empty element, such as `<a x="1"/>`. Then `tagEnd` must equal
!   `tagStart`. The routine stores the name and the attributes.
! - A tag with a start and an end, such as `<a>...</a>`. The two names
!   must match. The routine stores the name and the attributes.
!
! For a tag with a start and an end, the routine then looks for child
! tags.
!
! 1. If the tag has children, the routine calls itself for each child.
!    It sets the `parent` of each child to this tag.
! 2. If the tag has no children, the text between the start tag and the
!    end tag becomes the `content`. The routine removes the blanks, tabs
!    and line endings around the text. It keeps those inside the text.
!
! A debug build raises an error in three cases.
!
! - The tag kinds do not fit.
! - The start and end names differ, or one of them is not valid.
! - The routine cannot read the attributes.
!
! Changes:
!   - 2026-12-15: removed the unused argument `lines`
!   - 2026-12-15: removes blanks and line endings around the content
!   - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 2](|classes|XMLFile/examples/Initiate_test_2.F90)
! - [test 3](|classes|XMLFile/examples/Initiate_test_3.F90)
! - [test 4](|classes|XMLFile/examples/Initiate_test_4.F90)
!   with blanks around the content
!
! See also: [[obj_Set]], [[obj_Deallocate]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE obj_Initiate(obj, cachedFile, iTag, &
    & tagStart, tagEnd)
    CLASS(XMLTag_), TARGET, INTENT(INOUT) :: obj
    !! the tag to build
    CHARACTER(LEN=1), INTENT(IN) :: cachedFile(:)
    !! the characters of the file, as made by `BuildCache`
    INTEGER(I4B), INTENT(IN) :: iTag(:, :)
    !! position and kind of each tag in `cachedFile`. For tag `k`,
    !! `iTag(1, k)` is the start, `iTag(2, k)` is the end and
    !! `iTag(3, k)` is the kind, such as `START_TAG` or `END_TAG`
    INTEGER(I4B), INTENT(IN) :: tagStart
    !! index in `iTag` of the first tag of this element
    INTEGER(I4B), INTENT(IN) :: tagEnd
    !! index in `iTag` of the last tag of this element
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the parts of an `XMLTag_` object that are given.
!
! Each optional argument that is present changes one part of the tag.
! Arguments that are absent leave the tag as it is.
!
! 1. `name` sets the tag name.
! 2. `attrName` and `attrValue` set one attribute. Give both.
! 3. `attrNames` and `attrValues` set several attributes. Give both.
! 4. `parent` sets the parent tag.
! 5. `children` replaces the child tags. The tag stores a copy of them,
!    and the routine frees the old children.
! 6. `indent` sets the indent.
! 7. `isSelfClosing` sets the self-closing flag.
! 8. `content` sets the text content.
!
! @note
! Give attribute values without quotes, for example `String("4")`. The
! routines that write a tag add the quotes.
! @endnote
!
! @note
! The routine sets `indent` before `content`. With `isContentIndented`,
! the content uses the new indent.
! @endnote
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Set_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Set(obj, name, content, attrName, attrValue, &
    & attrNames, attrValues, parent, children, indent, isSelfClosing, &
    & isContentIndented)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag to change
    TYPE(String), OPTIONAL, INTENT(IN) :: name
    !! the tag name
    TYPE(String), OPTIONAL, INTENT(IN) :: content
    !! the text content
    TYPE(String), OPTIONAL, INTENT(IN) :: attrName
    !! the name of one attribute; use with `attrValue`
    TYPE(String), OPTIONAL, INTENT(IN) :: attrValue
    !! the value of one attribute, without quotes; use with `attrName`
    TYPE(String), OPTIONAL, INTENT(IN) :: attrNames(:)
    !! the names of several attributes; use with `attrValues`
    TYPE(String), OPTIONAL, INTENT(IN) :: attrValues(:)
    !! the values of several attributes, without quotes,
    !! `SIZE(attrValues) = SIZE(attrNames)`
    TYPE(XMLTag_), OPTIONAL, TARGET, INTENT(INOUT) :: parent
    !! the parent tag
    TYPE(XMLTag_), OPTIONAL, INTENT(IN) :: children(:)
    !! the child tags; the tag stores a copy of them
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: indent
    !! the indent of the tag
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSelfClosing
    !! if `.TRUE.`, the tag has the form `<name/>`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isContentIndented
    !! if `.TRUE.`, the content goes on its own indented line.
    !! Default `.FALSE.`. Ignored unless `content` is present.
  END SUBROUTINE obj_Set
END INTERFACE

!----------------------------------------------------------------------------
!                                         Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Frees an `XMLTag_` object and all its children.
!
! This routine clears the name, the content and the attributes.
! It calls itself for each child tag, then frees the children.
! It sets the number of attributes to zero and nullifies `parent`.
!
! @note
! The tag owns its children. An array given to [[obj_SetChildren]] or
! [[obj_Set]] is not freed, because the tag holds a copy of it.
! @endnote
!
! Examples
!
! - [test 2](|classes|XMLFile/examples/Deallocate_test_2.F90)
!
! See also: [[obj_Initiate]], [[obj_Final]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag to free
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `XMLTag_`; it calls `Deallocate`.
!
! The compiler calls this routine when an `XMLTag_` object goes out of
! scope or you deallocate it. It frees the tag and its children.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(XMLTag_), INTENT(INOUT) :: obj
    !! the tag to free
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTagName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-04
! summary: Gets the name of an XML tag from its text.
!
! This routine reads the name from a start tag, an end tag or an empty
! element tag. The text `chars` must begin with `<` and end with `>`.
! The name stops at the first blank, tab or line ending. Otherwise it
! stops at the closing `>` or `/>`.
!
! A name must start with a letter, `_` or `:`. It may hold letters,
! digits, `-`, `.`, `_` and `:`. It must not start with `xml`, in upper
! or lower case. If the text is not a tag or the name is not valid, the
! routine returns an empty `tagname` and a negative `ierr`. A debug build
! also raises an error.
!
! This routine comes from the Futility library, file `FileType_XML.F90`:
! https://github.com/CASL/Futility/blob/master/src/FileType_XML.F90
!
! Changes:
!   - 2026-12-15: accepts an empty element without a blank: `<a/>`
!   - 2026-12-15: accepts `.` in a name and rejects a backtick
!   - 2026-12-15: returns -4 for a name that starts with `xml`
!   - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 3](|classes|XMLFile/examples/Import_test_3.F90), through `Import`
! - [test 5](|classes|XMLFile/examples/Import_test_5.F90), through `Import`
! - [test 3](|classes|XMLFile/examples/Initiate_test_3.F90), `Initiate`
!
! See also: [[ConvertCharArrayToStr]]

INTERFACE
  MODULE SUBROUTINE GetTagName(chars, tagname, ierr)
    CHARACTER(LEN=1), INTENT(IN) :: chars(:)
    !! the full tag text, from `<` to `>`
    TYPE(String), INTENT(INOUT) :: tagname
    !! the tag name; empty if an error occurs
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! error code
    !!  0: success.
    !! -1: `chars` is not a tag.
    !! -2: illegal first character of the name.
    !! -3: illegal character in the name.
    !! -4: the name starts with "xml".
  END SUBROUTINE GetTagName
END INTERFACE

!----------------------------------------------------------------------------
!                                          ConvertCharArrayToStr@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Converts an array of characters to a `String`.
!
! This routine joins the elements of `chars` into one string and
! stores it in `strobj`. It does not trim blanks.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/ConvertCharArrayToStr_test_1.F90)
!
! See also: [[GetTagName]]

INTERFACE
  MODULE PURE SUBROUTINE ConvertCharArrayToStr(chars, strobj)
    CHARACTER(LEN=1), INTENT(IN) :: chars(:)
    !! the characters to join
    TYPE(String), INTENT(INOUT) :: strobj
    !! the resulting string
  END SUBROUTINE ConvertCharArrayToStr
END INTERFACE

!----------------------------------------------------------------------------
!                                            ParseTagAttributes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Reads the attribute names and values of a start tag.
!
! This routine reads the attributes from the text of one start tag or
! empty element tag. The text must begin with `<` and end with `>`.
! A value must be in single or double quotes. It may contain `=` and
! the other kind of quote.
!
! The routine allocates `attrNames` and `attrValues`. It stores the
! values without their quotes. The text may have blanks around `=`.
!
! If an error occurs, `ierr` is not zero. Then `tAttributes` is zero,
! and the routine does not allocate `attrNames` and `attrValues`.
!
! Changes:
!
!   - 2026-12-15: accepts `=` inside a value
!   - 2026-12-15: accepts a blank between `=` and a single quote
!   - 2026-12-15: returns no attributes if an error occurs
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/ParseTagAttributes_test_1.F90)
! - [test 2](|classes|XMLFile/examples/ParseTagAttributes_test_2.F90)
!
! See also: [[GetTagName]]

INTERFACE
  MODULE SUBROUTINE ParseTagAttributes(chars, tAttributes, attrNames, &
    & attrValues, ierr)
    CHARACTER(LEN=*), INTENT(IN) :: chars
    !! the text of the start tag, from `<` to `>`
    INTEGER(I4B), INTENT(OUT) :: tAttributes
    !! number of attributes in the tag
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: attrNames(:)
    !! names of the attributes, size `tAttributes`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: attrValues(:)
    !! values of the attributes, size `tAttributes`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! error code
    !!  0: no error.
    !! -1: `chars` does not start with `<` and end with `>`.
    !! -2: the text holds `==` outside a value.
    !! -3: bad attribute name.
    !! -4: bad attribute value.
  END SUBROUTINE ParseTagAttributes
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetChildTagInfo@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Finds the child elements of one XML element.
!
! This routine looks at the tags from `tagStart + 1` to `tagEnd - 1`.
! It counts the elements that sit directly below the element. It
! also returns the first and last tag index of each child.
!
! An empty element tag is a child with equal first and last index.
! A start tag and its end tag form one child.
!
! If a start tag has no matching end tag, `ierr` is -2 and `tChild`
! is zero. If no tag lies between `tagStart` and `tagEnd`, `ierr` is
! -1 and `tChild` is zero.
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE PURE SUBROUTINE GetChildTagInfo(tagStart, tagEnd, iTag, tChild, &
    & childTags, ierr)
    INTEGER(I4B), INTENT(IN) :: tagStart
    !! The index of the first tag
    INTEGER(I4B), INTENT(IN) :: tagEnd
    !! The index of the last tag
    INTEGER(I4B), INTENT(IN) :: iTag(:, :)
    !! position and kind of each tag; `iTag(3, k)` is the kind
    INTEGER(I4B), INTENT(OUT) :: tChild
    !! the number of child elements
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: childTags(:, :)
    !! the first and last tag index of each child, shape `[2, tChild]`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! error code
    !!  0: no error
    !! -1: no tag between `tagStart` and `tagEnd`
    !! -2: a start tag has no matching end tag
  END SUBROUTINE GetChildTagInfo
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Write@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Writes an XML element and its children to an open unit.
!
! The routine writes nothing if the tag has no name. Otherwise it
! writes one of three forms.
!
! 1. If the tag has children, it writes the start tag, each child and
!    the end tag. It ignores `content` in this case.
! 2. If the tag has content, it writes the start tag, the content on
!    its own line and the end tag.
! 3. Otherwise it writes an empty element tag, such as `<a x="1"/>`.
!
! The routine puts attribute values in double quotes.
!
! Examples
!
! - [test 2](|classes|XMLFile/examples/Export_test_2.F90)
! - [test 1](|classes|XMLFile/examples/Export_test_1.F90)
!   through `XMLFile_`
!
! See also: [[obj_Write]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, unitNo, nindent)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to write
    INTEGER(I4B), INTENT(IN) :: unitNo
    !! the unit of an open file
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nindent
    !! the nesting level; each level adds two blanks. Default 0
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                        isEmpty@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns `.TRUE.` if the tag has no content and no children.
!
! The routine ignores the name and the attributes. Blank content counts
! as no content.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the tag is empty
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetContent_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Initiate_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION obj_IsEmpty(obj) RESULT(Ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to test
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the tag is empty
  END FUNCTION obj_IsEmpty
END INTERFACE

!----------------------------------------------------------------------------
!                                                       hasParent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns `.TRUE.` if the tag has a parent tag.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `parent` points to a tag
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetParent_test_1.F90)
!
! See also: [[obj_GetParentPointer]]

INTERFACE
  MODULE PURE FUNCTION obj_HasParent(obj) RESULT(Ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to test
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the tag has a parent
  END FUNCTION obj_HasParent
END INTERFACE

!----------------------------------------------------------------------------
!                                                getParentPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns a pointer to the parent of the tag.
!
! The pointer is not associated if the tag has no parent. Test it with
! [[obj_HasParent]] first.
!
! Returns:
!   ans : `CLASS(XMLTag_), POINTER` - the parent tag
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetParent_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetParentPointer(obj) RESULT(Ans)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag whose parent to return
    CLASS(XMLTag_), POINTER :: ans
    !! pointer to the parent tag
  END FUNCTION obj_GetParentPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                       setParent@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Makes a tag the parent of `obj`.
!
! This routine points `obj%parent` at `parent`. It does not copy `parent`
! and does not add `obj` to the children of `parent`.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetParent_test_1.F90)
!
! See also: [[obj_HasParent]], [[obj_GetParentPointer]]

INTERFACE
  MODULE PURE SUBROUTINE obj_SetParent(obj, parent)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag whose parent to set
    CLASS(XMLTag_), TARGET, INTENT(INOUT) :: parent
    !! the parent tag; it must outlive `obj`
  END SUBROUTINE obj_SetParent
END INTERFACE

!----------------------------------------------------------------------------
!                                                    hasChildren@getMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns `.TRUE.` if the tag has child tags.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `children` points to tags
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetChildren_test_1.F90)
!
! See also: [[obj_GetChildrenPointer]]

INTERFACE
  MODULE PURE FUNCTION obj_HasChildren(obj) RESULT(Ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to test
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the tag has children
  END FUNCTION obj_HasChildren
END INTERFACE

!----------------------------------------------------------------------------
!                                              getChildrenPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns a pointer to the child tags.
!
! The pointer is not associated if the tag has no children. Test it with
! [[obj_HasChildren]] first.
!
! Returns:
!   ans : `CLASS(XMLTag_), POINTER` - the child tags, rank 1
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetChildren_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetChildrenPointer(obj) RESULT(Ans)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag whose children to return
    CLASS(XMLTag_), POINTER :: ans(:)
    !! pointer to the child tags
  END FUNCTION obj_GetChildrenPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                              getAttributes@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns copies of all attribute names and values of a tag.
!
! The routine frees `names` and `values` if they hold data. It then
! allocates them with one entry per attribute, in the order you added
! the attributes. Both arrays have size zero if the tag has no attributes.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetAttribute_test_1.F90)
!
! See also: [[obj_GetAttributeValue]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetAttributes(obj, names, values)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to read
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: names(:)
    !! the attribute names, size `obj%tAttributes`
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: values(:)
    !! the attribute values, size `obj%tAttributes`
  END SUBROUTINE obj_GetAttributes
END INTERFACE

!----------------------------------------------------------------------------
!                                              getAttributeValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns the value of the attribute with a given name.
!
! If no attribute has this name, `value` is an empty string.
! If several attributes share the name, the routine returns the first.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetAttribute_test_1.F90)
!
! See also: [[obj_GetAttributes]]

INTERFACE
  MODULE PURE SUBROUTINE obj_GetAttributeValue(obj, name, value)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to read
    TYPE(String), INTENT(IN) :: name
    !! the attribute name to look for
    TYPE(String), INTENT(INOUT) :: value
    !! the attribute value as stored, without quotes
  END SUBROUTINE obj_GetAttributeValue
END INTERFACE

!----------------------------------------------------------------------------
!                                                      setContent@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Sets the text content of a tag.
!
! If `isContentIndented` is `.FALSE.`, the routine stores `content` as
! given. This is the default.
!
! If `isContentIndented` is `.TRUE.`, the stored text is a line feed,
! `obj%indent + 2` blanks, `content` and a line feed. The content then
! sits on its own indented line when you write the tag.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetContent_test_1.F90)
!
! See also: [[obj_GetContent]]

INTERFACE
  MODULE PURE SUBROUTINE obj_SetContent(obj, content, isContentIndented)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag to change
    TYPE(String), INTENT(IN) :: content
    !! the text content
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isContentIndented
    !! if `.TRUE.`, the content goes on its own indented line.
    !! Default `.FALSE.`.
  END SUBROUTINE obj_SetContent
END INTERFACE

!----------------------------------------------------------------------------
!                                                   getContent@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns the text content of a tag.
!
! The result holds the content as stored, including any line
! feeds and blanks added by [[obj_SetContent]].
!
! Returns:
!   ans : `TYPE(String)` - the text content
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetContent_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetContent(obj) RESULT(ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to read
    TYPE(String) :: ans
    !! the text content
  END FUNCTION obj_GetContent
END INTERFACE

!----------------------------------------------------------------------------
!                                                    setName@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Sets the name of a tag.
!
! The routine does not check that `name` is a valid XML name.
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Set_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, name)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag to change
    TYPE(String), INTENT(IN) :: name
    !! the new name
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                     setChildren@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Sets the child tags of a tag.
!
! 1. The routine copies `children`, with all the tags below them.
! 2. If `obj` already has children, the routine frees them.
! 3. The copies become the children of `obj`.
! 4. Each copy gets `obj` as its parent.
!
! If `children` is empty, `obj` has no children afterwards.
!
! @note
! `obj` owns the copies, and `Deallocate` frees them. You still own
! `children`. A later change to `children` does not change `obj`.
! @endnote
!
! Changes:
!   - 2026-12-15: copies `children` instead of pointing to them
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetChildren_test_1.F90)
! - [test 2](|classes|XMLFile/examples/SetChildren_test_2.F90)
!
! See also: [[obj_HasChildren]], [[obj_SetParent]]

INTERFACE
  MODULE SUBROUTINE obj_SetChildren(obj, children)
    CLASS(XMLTag_), TARGET, INTENT(INOUT) :: obj
    !! the tag whose children to set
    TYPE(XMLTag_), INTENT(IN) :: children(:)
    !! the child tags; `obj` stores a copy of them
  END SUBROUTINE obj_SetChildren
END INTERFACE

!----------------------------------------------------------------------------
!                                                  setAttribute@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Sets one attribute, a name and a value, of a tag.
!
! If the tag has an attribute with this `name`, the routine changes its
! value. Otherwise it appends the pair to the attributes of `obj`. Give
! `value` without quotes. The routines that write a tag add them.
!
! Changes:
!   - 2026-12-15: an existing name is no longer added a second time
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetAttribute_test_1.F90)
! - [test 2](|classes|XMLFile/examples/SetAttribute_test_2.F90)
!
! See also: [[obj_SetAttributes]], [[obj_GetAttributeValue]]

INTERFACE
  MODULE SUBROUTINE obj_SetAttribute(obj, name, value)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag to change
    TYPE(String), INTENT(IN) :: name
    !! the attribute name
    TYPE(String), INTENT(IN) :: value
    !! the attribute value, without quotes
  END SUBROUTINE obj_SetAttribute
END INTERFACE

!----------------------------------------------------------------------------
!                                                  setAttributes@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Sets several attributes, names and values, of a tag.
!
! The routine calls `setAttribute` once for each name, in order. A name
! that the tag already has gets the new value.
! Give each value without quotes. The routines that write a tag add them.
!
! @note
! `values` must have at least as many entries as `names`.
! @endnote
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/SetAttributes_test_1.F90)
!
! See also: [[obj_SetAttribute]]

INTERFACE
  MODULE SUBROUTINE obj_SetAttributes(obj, names, values)
    CLASS(XMLTag_), INTENT(INOUT) :: obj
    !! the tag to change
    TYPE(String), INTENT(IN) :: names(:)
    !! the attribute names
    TYPE(String), INTENT(IN) :: values(:)
    !! the attribute values, without quotes; `values(i)` belongs to
    !! `names(i)`
  END SUBROUTINE obj_SetAttributes
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Prints a message, then a tag and its children as XML text.
!
! The routine writes to the unit `unitNo`, or to the screen if `unitNo`
! is absent. It writes nothing if the tag has no name.
!
! The first line is `msg`. The tag follows on the next lines, in the
! layout of [[obj_Export]] without indent.
!
! Changes:
!   - 2026-12-15: prints `msg` on the first line
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Display_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Display_test_2.F90)
!
! See also: [[obj_Write]], [[obj_Export]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to print
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! the message to print on the first line
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! the unit to write to; default is the standard output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Write@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Writes the text of one tag to an open unit, as one record.
!
! The routine writes the text that `Stringify` returns for the same
! options. It then appends `endRecord`. It writes the tag only, not its
! children.
!
! If the write fails, a debug build raises an error.
!
! Changes:
!   - 2026-12-23: only debug builds check for errors
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Write_test_1.F90)
!
! See also: [[obj_Stringify]]

INTERFACE
  MODULE SUBROUTINE obj_Write(obj, unitNo, isIndented, &
    & isContentIndented, onlyStart, onlyContent, onlyEnd, &
    & endRecord)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag to write
    INTEGER(I4B), INTENT(IN) :: unitNo
    !! the unit to write to; it must be open
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isIndented
    !! if `.TRUE.`, the start tag starts with `obj%indent` spaces
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isContentIndented
    !! if `.TRUE.`, the content goes on its own line, indented; default
    !! is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyStart
    !! if `.TRUE.`, writes only the start tag; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyContent
    !! if `.TRUE.`, writes only the content; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyEnd
    !! if `.TRUE.`, writes only the end tag; default is `.FALSE.`
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: endRecord
    !! text appended to the record; default is an empty string
  END SUBROUTINE obj_Write
END INTERFACE

!----------------------------------------------------------------------------
!                                                        StartTag@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Returns the start tag of a tag as text.
!
! The text has the form `<name a="1" b="2">`. The routine puts each
! stored attribute value in double quotes.
!
! Changes:
!   - 2026-12-15: adds the quotes; values are stored without them
!
! Returns:
!   ans : CHARACTER(LEN=:), ALLOCATABLE - the start tag
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/StartTag_test_1.F90)
! - [test 2](|classes|XMLFile/examples/StartTag_test_2.F90)
!
! See also: [[obj_EndTag]], [[obj_SelfClosingTag]]

INTERFACE
  MODULE PURE FUNCTION obj_StartTag(obj, isIndented) RESULT(Ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isIndented
    !! if `.TRUE.`, the text starts with `obj%indent` spaces; default is
    !! `.FALSE.`
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! the start tag
  END FUNCTION obj_StartTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                         EndTag@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Returns the end tag of a tag as text.
!
! The text has the form `</name>`.
!
! Returns:
!   ans : CHARACTER(LEN=:), ALLOCATABLE - the end tag
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/StartTag_test_1.F90)
!
! See also: [[obj_StartTag]], [[obj_SelfClosingTag]]

INTERFACE
  MODULE PURE FUNCTION obj_EndTag(obj, isIndented) RESULT(Ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isIndented
    !! if `.TRUE.`, the text starts with `obj%indent` spaces; default is
    !! `.FALSE.`
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! the end tag
  END FUNCTION obj_EndTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                SelfClosingTag@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the self-closing tag of a tag as text.
!
! The text has the form `<name a="1" b="2"/>`. The routine puts each
! stored attribute value in double quotes.
!
! Changes:
!   - 2026-12-15: adds the quotes; values are stored without them
!
! Returns:
!   ans : CHARACTER(LEN=:), ALLOCATABLE - the self-closing tag
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/StartTag_test_1.F90)
! - [test 2](|classes|XMLFile/examples/StartTag_test_2.F90)
!
! See also: [[obj_StartTag]], [[obj_EndTag]]

INTERFACE
  MODULE PURE FUNCTION obj_SelfClosingTag(obj, isIndented) RESULT(Ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isIndented
    !! if `.TRUE.`, the text starts with `obj%indent` spaces; default is
    !! `.FALSE.`
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! the self-closing tag
  END FUNCTION obj_SelfClosingTag
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Stringify@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-13
! summary: Returns the text of one tag, without its children.
!
! By default the text holds the start tag, the content and the end tag.
! The `only*` options select one part instead. They are checked in the
! order `onlyStart`, `onlyContent`, `onlyEnd`.
!
! If `obj%isSelfClosing` is true, the default text is the self-closing
! tag, and the content is not included. If the tag has no name, the
! default text is empty. With `onlyContent` and a blank content, the text
! is empty too.
!
! Changes:
!   - 2026-12-15: returns an empty text for `onlyContent` without content
!
! Returns:
!   ans : CHARACTER(LEN=:), ALLOCATABLE - the text of the tag
!
! Examples
!
! - [test 1](|classes|XMLFile/examples/Stringify_test_1.F90)
! - [test 2](|classes|XMLFile/examples/Stringify_test_2.F90)
!
! See also: [[obj_Write]], [[obj_StartTag]], [[obj_EndTag]],
! [[obj_SelfClosingTag]]

INTERFACE
  MODULE PURE FUNCTION obj_Stringify(obj, isIndented, &
    & isContentIndented, onlyStart, onlyContent, onlyEnd) RESULT(Ans)
    CLASS(XMLTag_), INTENT(IN) :: obj
    !! the tag
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isIndented
    !! if `.TRUE.`, the start tag starts with `obj%indent` spaces; default
    !! is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isContentIndented
    !! if `.TRUE.`, the content goes on its own line, indented by
    !! `obj%indent + 2` spaces; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyStart
    !! if `.TRUE.`, returns only the start tag; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyContent
    !! if `.TRUE.`, returns only the content; default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyEnd
    !! if `.TRUE.`, returns only the end tag; default is `.FALSE.`
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! the text of the tag
  END FUNCTION obj_Stringify
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------
END MODULE XMLTag_Class
