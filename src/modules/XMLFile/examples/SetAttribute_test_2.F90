!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Change the value of an attribute that an XMLTag already has
!
! SetAttribute changes the value when the tag has an attribute of the
! same name. It does not add the name a second time. SetAttributes does
! the same for each name of the list.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetName(String("a"))
CALL obj%SetAttribute(name=String("x"), value=String('"1"'))

! Test 1: the only attribute gets a new value
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  CALL obj%SetAttribute(name=String("x"), value=String('"2"'))
  CALL obj%GetAttributes(names=names, values=values)
  CALL OK(SIZE(names) .EQ. 1, "SetAttribute: still 1 attribute")
  CALL OK(obj%StartTag() .EQ. '<a x="2">', "SetAttribute: new value")
END BLOCK

! Test 2: the order is kept when the first of two attributes changes
BLOCK
  CALL obj%SetAttribute(name=String("y"), value=String('"5"'))
  CALL obj%SetAttribute(name=String("x"), value=String('"3"'))
  CALL OK(obj%StartTag() .EQ. '<a x="3" y="5">', &
          "SetAttribute: order of 2 attributes")
END BLOCK

! Test 3: SetAttributes with one present name and one new name
BLOCK
  CALL obj%SetAttributes(names=[String("y"), String("z")], &
                         values=[String('"6"'), String('"7"')])
  CALL OK(obj%StartTag() .EQ. '<a x="3" y="6" z="7">', &
          "SetAttributes: present name and new name")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
