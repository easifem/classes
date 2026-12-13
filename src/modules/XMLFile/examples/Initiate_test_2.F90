!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an XMLTag from a cached character array
!
! XMLTag Initiate builds a tag and its children from a character
! array. iTag(1:2, i) holds the positions of "<" and ">" of tag i, and
! iTag(3, i) its kind (START_TAG, END_TAG, EMPTY_ELEMENT_TAG).
! XMLFile Import builds these arrays; this test builds them in the
! helper MakeTags.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: END_TAG
USE XMLTag_Class, ONLY: EMPTY_ELEMENT_TAG
USE XMLTag_Class, ONLY: START_TAG
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: text = '<a x="1"><b>hi</b><c y="2"/></a>'
TYPE(XMLTag_), TARGET :: obj
CHARACTER(1), ALLOCATABLE :: cache(:)
INTEGER(I4B), ALLOCATABLE :: iTag(:, :)
INTEGER(I4B) :: nTags
CLASS(XMLTag_), POINTER :: kids(:)

CALL e%SetQuietMode(math%yes)

CALL MakeTags(text, cache, iTag, nTags)
CALL obj%Initiate(cachedFile=cache, iTag=iTag, lines=[LEN(text)], &
                  tagStart=1, tagEnd=nTags)

! Test 1: the element name and its attribute
BLOCK
  TYPE(String) :: val
  CALL OK(obj%name == "a", "Initiate: name")
  CALL obj%GetAttributeValue(name=String("x"), value=val)
  CALL OK(val == "1", "Initiate: attribute value (no quotes)")
END BLOCK

! Test 2: the children
BLOCK
  TYPE(String) :: val
  CALL OK(obj%HasChildren(), "Initiate: has children")
  kids => obj%GetChildrenPointer()
  CALL OK(SIZE(kids) .EQ. 2, "Initiate: 2 children")
  CALL OK(kids(1)%name == "b", "Initiate: child 1 name")
  CALL OK(kids(1)%GetContent() == "hi", "Initiate: child 1 content")
  CALL OK(kids(1)%HasParent(), "Initiate: child 1 has a parent")
  CALL OK(kids(2)%name == "c", "Initiate: child 2 (empty element)")
  CALL kids(2)%GetAttributeValue(name=String("y"), value=val)
  CALL OK(val == "2", "Initiate: child 2 attribute")
  CALL OK(kids(2)%IsEmpty(), "Initiate: child 2 is empty")
  NULLIFY (kids)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

!> Split str into a character array and locate its tags
SUBROUTINE MakeTags(str, chars, tags, n)
  CHARACTER(*), INTENT(IN) :: str
  CHARACTER(1), ALLOCATABLE, INTENT(OUT) :: chars(:)
  INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: tags(:, :)
  INTEGER(I4B), INTENT(OUT) :: n
  INTEGER(I4B) :: ii

  ALLOCATE (chars(LEN(str)))
  DO ii = 1, LEN(str)
    chars(ii) = str(ii:ii)
  END DO
  n = COUNT(chars .EQ. "<")
  ALLOCATE (tags(3, n))
  n = 0
  DO ii = 1, LEN(str)
    IF (chars(ii) .EQ. "<") THEN
      n = n + 1
      tags(1, n) = ii
    ELSE IF (chars(ii) .EQ. ">") THEN
      tags(2, n) = ii
      IF (chars(tags(1, n) + 1) .EQ. "/") THEN
        tags(3, n) = END_TAG
      ELSE IF (chars(ii - 1) .EQ. "/") THEN
        tags(3, n) = EMPTY_ELEMENT_TAG
      ELSE
        tags(3, n) = START_TAG
      END IF
    END IF
  END DO
END SUBROUTINE MakeTags

END PROGRAM main
