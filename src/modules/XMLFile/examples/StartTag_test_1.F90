!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Make the start, end and self-closing tags of an XMLTag
!
! StartTag returns <name attr=value ...>, EndTag returns </name> and
! SelfClosingTag returns <name attr=value .../>. The values are written
! as stored, so they must carry their own quotes. With isIndented the
! tag is preceded by indent blanks.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Set(name=String("Piece"), attrName=String("n"), &
             attrValue=String('"4"'), indent=2)

! Test 1: StartTag
BLOCK
  CALL OK(obj%StartTag() .EQ. '<Piece n="4">', "StartTag")
  CALL OK(obj%StartTag(isIndented=math%yes) .EQ. '  <Piece n="4">', &
          "StartTag (indented)")
  CALL OK(obj%StartTag(isIndented=math%no) .EQ. '<Piece n="4">', &
          "StartTag (isIndented false)")
END BLOCK

! Test 2: EndTag
BLOCK
  CALL OK(obj%EndTag() .EQ. '</Piece>', "EndTag")
  CALL OK(obj%EndTag(isIndented=math%yes) .EQ. '  </Piece>', &
          "EndTag (indented)")
END BLOCK

! Test 3: SelfClosingTag
BLOCK
  CALL OK(obj%SelfClosingTag() .EQ. '<Piece n="4"/>', "SelfClosingTag")
  CALL OK(obj%SelfClosingTag(isIndented=math%yes) .EQ. &
          '  <Piece n="4"/>', "SelfClosingTag (indented)")
END BLOCK

! Test 4: a tag without attributes
BLOCK
  TYPE(XMLTag_) :: tag
  CALL tag%SetName(String("Points"))
  CALL OK(tag%StartTag() .EQ. '<Points>', "StartTag (no attributes)")
  CALL OK(tag%SelfClosingTag() .EQ. '<Points/>', &
          "SelfClosingTag (no attributes)")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
