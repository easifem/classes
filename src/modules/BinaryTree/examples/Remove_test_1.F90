!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Remove(value) removes a value from an IntBinaryTree_
!
! Remove(value) finds the node that holds value and takes it out of
! the tree. The value itself is not deallocated.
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

  ! Test 1: remove a leaf
  BLOCK
    INTEGER(I4B) :: got(10), n

    CALL tree%Remove(IntTreeData_(1))
    CALL InOrder(tree, got, n)
    CALL OK(tree%Size() .EQ. 5, "Remove(value): leaf, Size")
    CALL OK(n .EQ. 5, "Remove(value): leaf, count")
    CALL OK(ALL(got(1:n) .EQ. [3, 4, 5, 7, 8]), &
            "Remove(value): leaf, values")
  END BLOCK

  ! Test 2: remove a node with one child
  BLOCK
    INTEGER(I4B) :: got(10), n

    CALL tree%Remove(IntTreeData_(8))
    CALL InOrder(tree, got, n)
    CALL OK(tree%Size() .EQ. 4, "Remove(value): one child, Size")
    CALL OK(ALL(got(1:n) .EQ. [3, 4, 5, 7]), &
            "Remove(value): one child, values")
  END BLOCK

  ! Test 3: remove the root, which has two children
  BLOCK
    INTEGER(I4B) :: got(10), n
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Remove(IntTreeData_(5))
    CALL InOrder(tree, got, n)
    CALL OK(tree%Size() .EQ. 3, "Remove(value): root, Size")
    CALL OK(ALL(got(1:n) .EQ. [3, 4, 7]), "Remove(value): root, values")
    p => tree%GetValuePointer()
    CALL OK(p%VALUE .EQ. 7, "Remove(value): root, new root")
  END BLOCK

  ! Test 4: removing a missing value changes nothing
  BLOCK
    CALL tree%Remove(IntTreeData_(100))
    CALL OK(tree%Size() .EQ. 3, "Remove(value): missing value")
  END BLOCK

  ! Test 5: a removed value is no longer found
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetNode(IntTreeData_(5))
    CALL OK(.NOT. sub%ASSOCIATED(), "Remove(value): 5 not found")
    CALL sub%Unlink()
  END BLOCK

  ! Test 6: the removed value itself is kept
  BLOCK
    CALL OK(vals(1)%VALUE .EQ. 5, "Remove(value): value kept")
  END BLOCK

  CALL tree%DEALLOCATE()

CONTAINS

  ! Collect the values in increasing order with GetMin and GetSuccessor
  SUBROUTINE InOrder(obj, ans, n)
    TYPE(IntBinaryTree_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(OUT) :: ans(:)
    INTEGER(I4B), INTENT(OUT) :: n

    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p

    n = 0
    node = obj%GetMin()
    walk: DO
      IF (.NOT. node%ASSOCIATED()) EXIT walk
      p => node%GetValuePointer()
      IF (.NOT. ASSOCIATED(p)) EXIT walk
      IF (n .GE. SIZE(ans)) EXIT walk
      n = n + 1
      ans(n) = p%VALUE
      node = node%GetSuccessor()
    END DO walk
    CALL node%Unlink()
  END SUBROUTINE InOrder

END PROGRAM main
