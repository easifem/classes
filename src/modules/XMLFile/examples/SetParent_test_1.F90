!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the parent of an XMLTag
!
! SetParent points the parent of a tag to another tag. The parent must
! have the TARGET attribute and outlive the child. HasParent tells if
! the parent is set; GetParentPointer returns it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_), TARGET :: parent, child
CLASS(XMLTag_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)

CALL parent%SetName(String("root"))
CALL child%SetName(String("leaf"))

! Test 1: a new tag has no parent
BLOCK
  CALL OK(.NOT. child%HasParent(), "HasParent: new tag")
  ptr => child%GetParentPointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "GetParentPointer: null for new tag")
END BLOCK

! Test 2: SetParent, HasParent and GetParentPointer
BLOCK
  CALL child%SetParent(parent)
  CALL OK(child%HasParent(), "SetParent: HasParent")
  ptr => child%GetParentPointer()
  CALL OK(ASSOCIATED(ptr), "GetParentPointer: associated")
  CALL OK(ptr%name == "root", "GetParentPointer: name of the parent")
END BLOCK

NULLIFY (ptr)
CALL child%DEALLOCATE()
CALL parent%DEALLOCATE()
END PROGRAM main
