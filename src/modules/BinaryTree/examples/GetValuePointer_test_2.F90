!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetValuePointer() returns the value stored at the root node
!
! Use it on the trees returned by GetNode, GetMin, GetMax,
! GetSuccessor and GetPredecessor.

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

  ! Test 1: a tree that is not initiated gives a null pointer
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => tree%GetValuePointer()
    CALL OK(.NOT. ASSOCIATED(p), "GetValuePointer(): not initiated")
  END BLOCK

  ! Test 2: an empty tree gives a null pointer
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Initiate()
    p => tree%GetValuePointer()
    CALL OK(.NOT. ASSOCIATED(p), "GetValuePointer(): empty tree")
  END BLOCK

  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 3: the root of the whole tree holds the first value
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => tree%GetValuePointer()
    CALL OK(ASSOCIATED(p, vals(1)), "GetValuePointer(): root value")
  END BLOCK

  ! Test 4: the root of a subtree
  BLOCK
    TYPE(IntBinaryTree_) :: sub
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(1)
    p => sub%GetValuePointer()
    CALL OK(ASSOCIATED(p, vals(3)), "GetValuePointer(): subtree value")
    CALL sub%Unlink()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
