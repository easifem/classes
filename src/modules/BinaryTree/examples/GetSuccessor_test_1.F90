!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Walk an IntBinaryTree_ in increasing order with GetSuccessor
!
! GetSuccessor returns the node with the next larger value. Start at
! GetMin and call GetSuccessor until the result is not associated.
!
! Tree used here (insert order 5, 3, 8, 1, 4, 7):
!
!         5
!       /   \
!      3     8
!     / \   /
!    1   4 7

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
  TYPE(IntTreeData_), TARGET :: vals(6)
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: keys(6) = [5, 3, 8, 1, 4, 7]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO

  CALL tree%Initiate()
  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 1: walk from the minimum gives all values in increasing order
  BLOCK
    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p
    INTEGER(I4B) :: got(10), n

    n = 0
    node = tree%GetMin()
    DO WHILE (node%ASSOCIATED() .AND. n .LT. SIZE(got))
      p => node%GetValuePointer()
      n = n + 1
      got(n) = p%VALUE
      node = node%GetSuccessor()
    END DO
    CALL node%Unlink()

    CALL OK(n .EQ. 6, "GetSuccessor: number of values")
    CALL OK(ALL(got(1:n) .EQ. [1, 3, 4, 5, 7, 8]), &
            "GetSuccessor: increasing order")
  END BLOCK

  ! Test 2: successor of a node with a right child (min of the right)
  BLOCK
    TYPE(IntBinaryTree_) :: node, next
    TYPE(IntTreeData_), POINTER :: p

    node = tree%GetNode(IntTreeData_(5))
    next = node%GetSuccessor()
    p => next%GetValuePointer()
    CALL OK(p%VALUE .EQ. 7, "GetSuccessor: of 5 is 7")
    CALL node%Unlink()
    CALL next%Unlink()
  END BLOCK

  ! Test 3: successor of a node without a right child (an ancestor)
  BLOCK
    TYPE(IntBinaryTree_) :: node, next
    TYPE(IntTreeData_), POINTER :: p

    node = tree%GetNode(IntTreeData_(4))
    next = node%GetSuccessor()
    p => next%GetValuePointer()
    CALL OK(p%VALUE .EQ. 5, "GetSuccessor: of 4 is 5")
    CALL node%Unlink()
    CALL next%Unlink()
  END BLOCK

  ! Test 4: the maximum has no successor
  BLOCK
    TYPE(IntBinaryTree_) :: node, next

    node = tree%GetMax()
    next = node%GetSuccessor()
    CALL OK(.NOT. next%ASSOCIATED(), "GetSuccessor: none for max")
    CALL OK(next%Size() .EQ. 0, "GetSuccessor: size 0 for max")
    CALL node%Unlink()
    CALL next%Unlink()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
