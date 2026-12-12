!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the children of an XMLTag
!
! SetChildren points the children of a tag to an array of tags and
! sets the parent of each child. It does not copy the array. Deallocate
! later frees the children with DEALLOCATE, so pass a whole array that
! was allocated through a pointer, as below.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_), TARGET :: obj
TYPE(XMLTag_), POINTER :: kids(:)
CLASS(XMLTag_), POINTER :: ptr(:), parent

CALL e%SetQuietMode(math%yes)

CALL obj%SetName(String("root"))

! Test 1: a new tag has no children
BLOCK
  CALL OK(.NOT. obj%HasChildren(), "HasChildren: new tag")
END BLOCK

! Test 2: SetChildren, HasChildren and GetChildrenPointer
BLOCK
  ALLOCATE (kids(2))
  CALL kids(1)%SetName(String("b"))
  CALL kids(2)%SetName(String("c"))
  CALL obj%SetChildren(kids)

  CALL OK(obj%HasChildren(), "SetChildren: HasChildren")
  ptr => obj%GetChildrenPointer()
  CALL OK(SIZE(ptr) .EQ. 2, "GetChildrenPointer: 2 children")
  CALL OK(ptr(1)%name == "b", "GetChildrenPointer: child 1")
  CALL OK(ptr(2)%name == "c", "GetChildrenPointer: child 2")
END BLOCK

! Test 3: SetChildren sets the parent of each child
BLOCK
  CALL OK(ptr(2)%HasParent(), "SetChildren: child has a parent")
  parent => ptr(2)%GetParentPointer()
  CALL OK(parent%name == "root", "SetChildren: parent is the tag")
END BLOCK

! obj owns the children now: Deallocate frees them
NULLIFY (ptr, parent, kids)
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%HasChildren(), "Deallocate: no children")

END PROGRAM main
