!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The children of an XMLTag are copies of the given tags
!
! SetChildren copies the given tags, with all the tags below them. Any
! array can be passed: here an ordinary array and an array section.
! Deallocate frees the copies and leaves the given array as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_), TARGET :: root, kids(3), leaf(1)
CLASS(XMLTag_), POINTER :: ptr(:), leafPtr(:), parent
TYPE(String) :: val

CALL e%SetQuietMode(math%yes)

CALL root%SetName(String("root"))
CALL leaf(1)%Set(name=String("leaf"), content=String("hi"))
CALL kids(1)%Set(name=String("b"), attrName=String("x"), &
                 attrValue=String("1"), children=leaf)
CALL kids(2)%SetName(String("c"))
CALL kids(3)%SetName(String("d"))

! Test 1: the children are copies, so a later change of kids has no effect
BLOCK
  CALL root%SetChildren(kids)
  CALL kids(1)%SetName(String("changed"))

  ptr => root%GetChildrenPointer()
  CALL OK(SIZE(ptr) .EQ. 3, "SetChildren: 3 children")
  CALL OK(ptr(1)%name == "b", "SetChildren: child 1 is a copy")
  CALL ptr(1)%GetAttributeValue(name=String("x"), value=val)
  CALL OK(val == "1", "SetChildren: attribute of child 1")
  CALL OK(.NOT. kids(2)%HasParent(), "SetChildren: kids has no parent")
END BLOCK

! Test 2: the tags below the children are copied too
BLOCK
  leafPtr => ptr(1)%GetChildrenPointer()
  CALL OK(SIZE(leafPtr) .EQ. 1, "SetChildren: 1 grandchild")
  CALL OK(leafPtr(1)%GetContent() == "hi", "SetChildren: grandchild")
  parent => leafPtr(1)%GetParentPointer()
  CALL OK(parent%name == "b", "SetChildren: parent of the grandchild")
END BLOCK

! Test 3: replace the children by an array section
BLOCK
  CALL root%SetChildren(kids(1:3:2))
  ptr => root%GetChildrenPointer()
  CALL OK(SIZE(ptr) .EQ. 2, "SetChildren (section): 2 children")
  CALL OK(ptr(1)%name == "changed", "SetChildren (section): child 1")
  CALL OK(ptr(2)%name == "d", "SetChildren (section): child 2")
END BLOCK

! Test 4: Deallocate frees the copies and keeps kids
BLOCK
  NULLIFY (ptr, leafPtr, parent)
  CALL root%DEALLOCATE()
  CALL OK(.NOT. root%HasChildren(), "Deallocate: no children")
  CALL OK(kids(2)%name == "c", "Deallocate: kids is unchanged")
  CALL OK(kids(1)%HasChildren(), "Deallocate: kids keeps its children")
END BLOCK

CALL kids(1)%DEALLOCATE()
END PROGRAM main
