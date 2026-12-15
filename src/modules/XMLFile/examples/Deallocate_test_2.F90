!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate an XMLTag
!
! XMLTag Deallocate clears the name, content and attributes, frees
! the children and nullifies the parent pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_), TARGET :: root, obj
TYPE(XMLTag_), POINTER :: kids(:)

CALL e%SetQuietMode(math%yes)

CALL obj%Set(name=String("a"), content=String("hi"), &
             attrName=String("x"), attrValue=String('"1"'))
CALL obj%SetParent(root)
ALLOCATE (kids(2))
CALL kids(1)%SetName(String("b"))
CALL kids(2)%SetName(String("c"))
CALL obj%SetChildren(kids)

CALL obj%DEALLOCATE()
DEALLOCATE (kids)

! Test 1: name, content and attributes are cleared
BLOCK
  TYPE(String), ALLOCATABLE :: names(:), values(:)
  CALL OK(obj%name == "", "Deallocate: name is empty")
  CALL OK(obj%GetContent() == "", "Deallocate: content is empty")
  CALL obj%GetAttributes(names=names, values=values)
  CALL OK(SIZE(names) .EQ. 0, "Deallocate: no attributes")
END BLOCK

! Test 2: parent and children are released
BLOCK
  CALL OK(.NOT. obj%HasParent(), "Deallocate: no parent")
  CALL OK(.NOT. obj%HasChildren(), "Deallocate: no children")
  CALL OK(obj%IsEmpty(), "Deallocate: IsEmpty")
END BLOCK

END PROGRAM main
