!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetMax and GetMaxPointer give the largest value
!
! GetMax returns the node with the largest value as a tree that
! shares its nodes with the source. GetMaxPointer returns a pointer
! to the largest value.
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

  ! Test 1: GetMaxPointer of a tree that is not initiated is null
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => tree%GetMaxPointer()
    CALL OK(.NOT. ASSOCIATED(p), "GetMaxPointer: not initiated")
  END BLOCK

  ! Test 2: GetMaxPointer and GetMax of an empty tree
  BLOCK
    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Initiate()
    p => tree%GetMaxPointer()
    CALL OK(.NOT. ASSOCIATED(p), "GetMaxPointer: empty tree")
    node = tree%GetMax()
    CALL OK(node%Size() .EQ. 0, "GetMax: empty tree size")
    CALL node%Unlink()
  END BLOCK

  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 3: GetMaxPointer points to the largest value
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => tree%GetMaxPointer()
    CALL OK(ASSOCIATED(p, vals(3)), "GetMaxPointer: largest value")
  END BLOCK

  ! Test 4: GetMax returns the node of the largest value
  BLOCK
    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p

    node = tree%GetMax()
    p => node%GetValuePointer()
    CALL OK(p%VALUE .EQ. 8, "GetMax: largest value")
    CALL OK(node%Size() .EQ. 1, "GetMax: size of the max node")
    CALL node%Unlink()
  END BLOCK

  ! Test 5: GetMax of a subtree
  BLOCK
    TYPE(IntBinaryTree_) :: sub
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(IntTreeData_(3))
    p => sub%GetMaxPointer()
    CALL OK(p%VALUE .EQ. 4, "GetMaxPointer: subtree of 3")
    CALL sub%Unlink()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
