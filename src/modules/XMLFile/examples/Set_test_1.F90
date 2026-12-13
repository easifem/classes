!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the name, attributes, indent and flags of an XMLTag
!
! Set calls SetName, SetAttribute, SetAttributes, SetParent,
! SetChildren and SetContent for the arguments that are present. It
! also sets the indent and the self-closing flag. Attribute values for
! StartTag and Stringify must carry their own quotes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: name, one attribute, indent and self-closing flag
BLOCK
  TYPE(XMLTag_) :: obj
  CALL obj%Set(name=String("Piece"), attrName=String("n"), &
               attrValue=String('"4"'), indent=2, isSelfClosing=math%yes)
  CALL OK(obj%name == "Piece", "Set: name")
  CALL OK(obj%Stringify(isIndented=math%yes) .EQ. '  <Piece n="4"/>', &
          "Set: indent, attribute and self-closing flag")
END BLOCK

! Test 2: a list of attributes and the content
BLOCK
  TYPE(XMLTag_) :: obj
  CALL obj%Set(name=String("a"), &
               attrNames=[String("x"), String("y")], &
               attrValues=[String('"1"'), String('"2"')], &
               content=String("hi"))
  CALL OK(obj%Stringify() .EQ. '<a x="1" y="2">hi</a>', &
          "Set: attribute list and content")
END BLOCK

! Test 3: SetName renames the tag
BLOCK
  TYPE(XMLTag_) :: obj
  CALL obj%Set(name=String("a"))
  CALL obj%SetName(String("b"))
  CALL OK(obj%name == "b", "SetName: name")
  CALL OK(obj%EndTag() .EQ. "</b>", "SetName: end tag")
END BLOCK

! Test 4: Set without arguments changes nothing
BLOCK
  TYPE(XMLTag_) :: obj
  CALL obj%Set(name=String("a"))
  CALL obj%Set()
  CALL OK(obj%name == "a", "Set (no arguments): name is kept")
END BLOCK

END PROGRAM main
