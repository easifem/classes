!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert(value) takes a pointer or a target variable
!
! The value argument of Insert is a pointer dummy. A pointer and a
! variable with the TARGET attribute are accepted, and the tree keeps
! a pointer to them. A temporary such as IntTreeData_(3) does not
! compile. A null pointer inserts nothing.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE IntBinaryTree_Class, ONLY: IntBinaryTree_
  USE IntTreeData_Class, ONLY: Initiate
  USE IntTreeData_Class, ONLY: IntTreeData_
  USE IntTreeData_Class, ONLY: IntTreeData_Pointer
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(IntBinaryTree_) :: tree
  TYPE(IntTreeData_), TARGET :: val
  TYPE(IntTreeData_), POINTER :: ptr, nullPtr, p

  CALL e%SetQuietMode(math%yes)

  CALL Initiate(val, 5)
  ptr => IntTreeData_Pointer(3)
  nullPtr => NULL()

  CALL tree%Initiate()

  ! Test 1: a pointer is stored, not copied
  BLOCK
    CALL tree%Insert(ptr)
    CALL OK(tree%Size() .EQ. 1, "Insert(pointer): Size")
    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, ptr), "Insert(pointer): pointer stored")
  END BLOCK

  ! Test 2: a target variable is stored, not copied
  BLOCK
    CALL tree%Insert(val)
    CALL OK(tree%Size() .EQ. 2, "Insert(target): Size")
    p => tree%GetMaxPointer()
    CALL OK(ASSOCIATED(p, val), "Insert(target): target stored")
  END BLOCK

  ! Test 3: a null pointer inserts nothing
  BLOCK
    CALL tree%Insert(nullPtr)
    CALL OK(tree%Size() .EQ. 2, "Insert(null): nothing inserted")
  END BLOCK

  CALL tree%DEALLOCATE()
  DEALLOCATE (ptr)

END PROGRAM main
