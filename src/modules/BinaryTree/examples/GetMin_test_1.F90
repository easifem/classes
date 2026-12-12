!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetMin and GetMinPointer give the smallest value
!
! GetMin returns the node with the smallest value as a tree that
! shares its nodes with the source. GetMinPointer returns a pointer
! to the smallest value.
!
! Tree used here (insert order 5, 3, 8, 1, 4):
!
!         5
!       /   \
!      3     8
!     / \
!    1   4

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
  TYPE(IntTreeData_), TARGET :: vals(5)
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: keys(5) = [5, 3, 8, 1, 4]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO

  ! Test 1: GetMinPointer of a tree that is not initiated is null
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => tree%GetMinPointer()
    CALL OK(.NOT. ASSOCIATED(p), "GetMinPointer: not initiated")
  END BLOCK

  ! Test 2: GetMinPointer and GetMin of an empty tree
  BLOCK
    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Initiate()
    p => tree%GetMinPointer()
    CALL OK(.NOT. ASSOCIATED(p), "GetMinPointer: empty tree")
    node = tree%GetMin()
    CALL OK(node%Size() .EQ. 0, "GetMin: empty tree size")
    CALL node%Unlink()
  END BLOCK

  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 3: GetMinPointer points to the smallest value
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(4)), "GetMinPointer: smallest value")
  END BLOCK

  ! Test 4: GetMin returns the node of the smallest value
  BLOCK
    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p

    node = tree%GetMin()
    p => node%GetValuePointer()
    CALL OK(p%VALUE .EQ. 1, "GetMin: smallest value")
    CALL OK(node%Size() .EQ. 1, "GetMin: size of the min node")
    CALL node%Unlink()
  END BLOCK

  ! Test 5: GetMin of a subtree
  BLOCK
    TYPE(IntBinaryTree_) :: sub
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(IntTreeData_(8))
    p => sub%GetMinPointer()
    CALL OK(p%VALUE .EQ. 8, "GetMinPointer: subtree of 8")
    CALL sub%Unlink()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
