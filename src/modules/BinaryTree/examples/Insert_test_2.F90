!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Insert one IntBinaryTree_ into another
!
! Insert(z) links the root node of z into the tree. The nodes are
! shared, not copied, so release z with Unlink, not Deallocate.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: I4B
  USE IntBinaryTree_Class, ONLY: IntBinaryTree_
  USE IntTreeData_Class, ONLY: Initiate
  USE IntTreeData_Class, ONLY: IntTreeData_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(IntBinaryTree_) :: tree
  TYPE(IntTreeData_), TARGET :: vals(3)
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: keys(3) = [5, 3, 8]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO

  CALL tree%Initiate()

  ! Test 1: insert a one-node tree into an empty tree
  BLOCK
    TYPE(IntBinaryTree_) :: z
    TYPE(IntTreeData_), POINTER :: p

    CALL z%Initiate()
    CALL z%Insert(vals(1))
    CALL tree%Insert(z)
    CALL z%Unlink()

    CALL OK(tree%Size() .EQ. 1, "Insert(z): Size into empty tree")
    p => tree%GetMinPointer()
    CALL OK(p%VALUE .EQ. 5, "Insert(z): value into empty tree")
  END BLOCK

  ! Test 2: insert one-node trees into a filled tree
  BLOCK
    TYPE(IntBinaryTree_) :: z
    TYPE(IntTreeData_), POINTER :: p

    DO ii = 2, 3
      CALL z%Initiate()
      CALL z%Insert(vals(ii))
      CALL tree%Insert(z)
      CALL z%Unlink()
    END DO

    CALL OK(tree%Size() .EQ. 3, "Insert(z): Size into filled tree")
    p => tree%GetMinPointer()
    CALL OK(p%VALUE .EQ. 3, "Insert(z): min value")
    p => tree%GetMaxPointer()
    CALL OK(p%VALUE .EQ. 8, "Insert(z): max value")
  END BLOCK

  ! Test 3: a tree that is not initiated is not inserted
  BLOCK
    TYPE(IntBinaryTree_) :: z

    CALL tree%Insert(z)
    CALL OK(tree%Size() .EQ. 3, "Insert(z): skip z without Initiate")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
