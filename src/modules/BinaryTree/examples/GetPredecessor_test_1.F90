!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Walk an IntBinaryTree_ in decreasing order with GetPredecessor
!
! GetPredecessor returns the node with the next smaller value. Start
! at GetMax and call GetPredecessor until the result is not
! associated.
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

  ! Test 1: walk from the maximum gives all values in decreasing order
  BLOCK
    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p
    INTEGER(I4B) :: got(10), n

    n = 0
    node = tree%GetMax()
    DO WHILE (node%ASSOCIATED() .AND. n .LT. SIZE(got))
      p => node%GetValuePointer()
      n = n + 1
      got(n) = p%VALUE
      node = node%GetPredecessor()
    END DO
    CALL node%Unlink()

    CALL OK(n .EQ. 6, "GetPredecessor: number of values")
    CALL OK(ALL(got(1:n) .EQ. [8, 7, 5, 4, 3, 1]), &
            "GetPredecessor: decreasing order")
  END BLOCK

  ! Test 2: predecessor of a node with a left child (max of the left)
  BLOCK
    TYPE(IntBinaryTree_) :: node, prev
    TYPE(IntTreeData_), POINTER :: p

    node = tree%GetNode(IntTreeData_(5))
    prev = node%GetPredecessor()
    p => prev%GetValuePointer()
    CALL OK(p%VALUE .EQ. 4, "GetPredecessor: of 5 is 4")
    CALL node%Unlink()
    CALL prev%Unlink()
  END BLOCK

  ! Test 3: predecessor of a node without a left child (an ancestor)
  BLOCK
    TYPE(IntBinaryTree_) :: node, prev
    TYPE(IntTreeData_), POINTER :: p

    node = tree%GetNode(IntTreeData_(7))
    prev = node%GetPredecessor()
    p => prev%GetValuePointer()
    CALL OK(p%VALUE .EQ. 5, "GetPredecessor: of 7 is 5")
    CALL node%Unlink()
    CALL prev%Unlink()
  END BLOCK

  ! Test 4: the minimum has no predecessor
  BLOCK
    TYPE(IntBinaryTree_) :: node, prev

    node = tree%GetMin()
    prev = node%GetPredecessor()
    CALL OK(.NOT. prev%ASSOCIATED(), "GetPredecessor: none for min")
    CALL OK(prev%Size() .EQ. 0, "GetPredecessor: size 0 for min")
    CALL node%Unlink()
    CALL prev%Unlink()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
