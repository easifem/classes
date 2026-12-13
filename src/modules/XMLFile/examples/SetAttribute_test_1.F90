!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add attributes to an XMLTag and read them back
!
! SetAttribute appends a name and a value to the attribute list.
! GetAttributes returns copies of the names and values. GetAttributeValue
! returns the value of one name, or an empty string if the name is not
! there.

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
CALL obj%SetAttribute(name=String("x"), value=String("1"))
CALL obj%SetAttribute(name=String("y"), value=String("two"))

! Test 1: GetAttributes returns the names and values in order
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  CALL obj%GetAttributes(names=names, values=values)
  CALL OK(SIZE(names) .EQ. 2, "GetAttributes: 2 names")
  CALL OK(SIZE(values) .EQ. 2, "GetAttributes: 2 values")
  CALL OK(names(1) == "x" .AND. names(2) == "y", "GetAttributes: names")
  CALL OK(values(1) == "1" .AND. values(2) == "two", &
          "GetAttributes: values")
END BLOCK

! Test 2: GetAttributeValue of a present name
BLOCK
  TYPE(String) :: val
  CALL obj%GetAttributeValue(name=String("y"), value=val)
  CALL OK(val == "two", "GetAttributeValue: present name")
END BLOCK

! Test 3: GetAttributeValue of a missing name gives an empty string
BLOCK
  TYPE(String) :: val
  CALL obj%GetAttributeValue(name=String("z"), value=val)
  CALL OK(val == "", "GetAttributeValue: missing name")
END BLOCK

! Test 4: GetAttributes of a tag without attributes
BLOCK
  TYPE(XMLTag_) :: tag
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  CALL tag%GetAttributes(names=names, values=values)
  CALL OK(SIZE(names) .EQ. 0, "GetAttributes: no attributes")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
