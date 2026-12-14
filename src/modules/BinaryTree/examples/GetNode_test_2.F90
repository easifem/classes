!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetNode(opt) returns the parent, left or right subtree
!
! opt = -2 gives the parent, -1 the left child, 0 the node itself
! and 1 the right child. The returned tree shares its nodes with the
! source tree. Release it with Unlink.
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

  CALL tree%Initiate()
  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 1: opt = 0 gives the root
  BLOCK
    TYPE(IntBinaryTree_) :: sub
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(0)
    p => sub%GetValuePointer()
    CALL OK(p%VALUE .EQ. 5, "GetNode(0): root")
    CALL sub%Unlink()
  END BLOCK

  ! Test 2: opt = -1 gives the left child
  BLOCK
    TYPE(IntBinaryTree_) :: sub
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(-1)
    p => sub%GetValuePointer()
    CALL OK(p%VALUE .EQ. 3, "GetNode(-1): left child")
    CALL sub%Unlink()
  END BLOCK

  ! Test 3: opt = 1 gives the right child
  BLOCK
    TYPE(IntBinaryTree_) :: sub
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(1)
    p => sub%GetValuePointer()
    CALL OK(p%VALUE .EQ. 8, "GetNode(1): right child")
    CALL sub%Unlink()
  END BLOCK

  ! Test 4: opt = -2 gives the parent
  BLOCK
    TYPE(IntBinaryTree_) :: sub, par
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(IntTreeData_(4))
    par = sub%GetNode(-2)
    p => par%GetValuePointer()
    CALL OK(p%VALUE .EQ. 3, "GetNode(-2): parent")
    CALL sub%Unlink()
    CALL par%Unlink()
  END BLOCK

  ! Test 5: the root has no parent, a leaf has no children
  BLOCK
    TYPE(IntBinaryTree_) :: sub, leaf

    sub = tree%GetNode(-2)
    CALL OK(.NOT. sub%ASSOCIATED(), "GetNode(-2): root has no parent")
    CALL sub%Unlink()

    leaf = tree%GetNode(IntTreeData_(8))
    sub = leaf%GetNode(-1)
    CALL OK(.NOT. sub%ASSOCIATED(), "GetNode(-1): leaf has no left")
    CALL sub%Unlink()
    sub = leaf%GetNode(1)
    CALL OK(.NOT. sub%ASSOCIATED(), "GetNode(1): leaf has no right")
    CALL sub%Unlink()
    CALL leaf%Unlink()
  END BLOCK

  ! Test 6: Size of the returned subtree
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetNode(-1)
    CALL OK(sub%Size() .EQ. 3, "GetNode(-1): subtree size")
    CALL sub%Unlink()
  END BLOCK

  ! Test 7: an invalid opt gives a tree without a sentinel
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetNode(7)
    CALL OK(.NOT. sub%ASSOCIATED(), "GetNode(7): invalid opt")
    CALL OK(sub%Size() .EQ. 0, "GetNode(7): invalid opt size")
    CALL sub%Unlink()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
