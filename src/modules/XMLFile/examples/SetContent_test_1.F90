!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the content of an XMLTag
!
! SetContent stores the content. With isContentIndented it stores a
! line feed, indent + 2 blanks, the content and a line feed. GetContent
! returns the stored content. IsEmpty is true when the tag has no
! content and no children.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a new tag is empty
BLOCK
  TYPE(XMLTag_) :: obj
  CALL OK(obj%IsEmpty(), "IsEmpty: new tag")
END BLOCK

! Test 2: SetContent and GetContent
BLOCK
  TYPE(XMLTag_) :: obj
  CALL obj%SetContent(content=String("hello"))
  CALL OK(obj%GetContent() == "hello", "SetContent: GetContent")
  CALL OK(.NOT. obj%IsEmpty(), "SetContent: not IsEmpty")
END BLOCK

! Test 3: SetContent with isContentIndented
BLOCK
  TYPE(XMLTag_) :: obj
  TYPE(String) :: ans
  CALL obj%Set(indent=2)
  CALL obj%SetContent(content=String("hi"), isContentIndented=math%yes)
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. &
          NEW_LINE("a")//"    hi"//NEW_LINE("a"), &
          "SetContent (indented): line feeds and indent + 2 blanks")
END BLOCK

! Test 4: blank content counts as empty
BLOCK
  TYPE(XMLTag_) :: obj
  CALL obj%SetContent(content=String("   "))
  CALL OK(obj%IsEmpty(), "IsEmpty: blank content")
END BLOCK

END PROGRAM main
