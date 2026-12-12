!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Convert an XMLTag to a character string
!
! Stringify returns the start tag, the content and the end tag. The
! flags onlyStart, onlyContent and onlyEnd return one part only. With
! isContentIndented the content goes on its own line, indented by
! indent + 2 blanks.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_) :: obj
CHARACTER(1), PARAMETER :: lf = NEW_LINE("a")

CALL e%SetQuietMode(math%yes)

CALL obj%Set(name=String("a"), attrName=String("x"), &
             attrValue=String('"1"'), content=String("hi"))

! Test 1: the whole element
BLOCK
  CALL OK(obj%Stringify() .EQ. '<a x="1">hi</a>', "Stringify")
END BLOCK

! Test 2: one part only
BLOCK
  CALL OK(obj%Stringify(onlyStart=math%yes) .EQ. '<a x="1">', &
          "Stringify (onlyStart)")
  CALL OK(obj%Stringify(onlyContent=math%yes) .EQ. 'hi', &
          "Stringify (onlyContent)")
  CALL OK(obj%Stringify(onlyEnd=math%yes) .EQ. '</a>', &
          "Stringify (onlyEnd)")
END BLOCK

! Test 3: content on its own line
BLOCK
  CALL OK(obj%Stringify(isContentIndented=math%yes) .EQ. &
          '<a x="1">'//lf//'  hi'//lf//'</a>', &
          "Stringify (isContentIndented)")
  CALL OK(obj%Stringify(onlyContent=math%yes, &
                        isContentIndented=math%yes) .EQ. '  hi', &
          "Stringify (onlyContent, isContentIndented)")
END BLOCK

! Test 4: a self-closing tag
BLOCK
  TYPE(XMLTag_) :: tag
  CALL tag%Set(name=String("b"), isSelfClosing=math%yes)
  CALL OK(tag%Stringify() .EQ. '<b/>', "Stringify (self-closing)")
END BLOCK

! Test 5: a tag without a name gives an empty string
BLOCK
  TYPE(XMLTag_) :: tag
  CALL OK(LEN(tag%Stringify()) .EQ. 0, "Stringify (no name)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
