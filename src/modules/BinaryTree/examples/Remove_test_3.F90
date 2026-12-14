!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Remove(z) frees the removed node
!
! After Remove(z) the node of z is freed and z has no sentinel. The
! value of the node is kept, and the rest of the tree stays valid.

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
  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 1: z has no sentinel after Remove
  BLOCK
    TYPE(IntBinaryTree_) :: z
    TYPE(IntTreeData_), POINTER :: p

    z = tree%GetMin()
    CALL tree%Remove(z)
    CALL OK(.NOT. z%ASSOCIATED(), "Remove(z): z has no sentinel")
    CALL OK(z%Size() .EQ. 0, "Remove(z): z Size is 0")
    CALL OK(tree%Size() .EQ. 2, "Remove(z): tree Size")
    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(1)), "Remove(z): new min")
    CALL OK(vals(2)%VALUE .EQ. 3, "Remove(z): value is kept")
  END BLOCK

  ! Test 2: removing the root keeps the rest of the tree
  BLOCK
    TYPE(IntBinaryTree_) :: z
    TYPE(IntTreeData_), POINTER :: p

    z = tree%GetNode(0)
    CALL tree%Remove(z)
    CALL OK(.NOT. z%ASSOCIATED(), "Remove(z): root z has no sentinel")
    p => tree%GetValuePointer()
    CALL OK(ASSOCIATED(p, vals(3)), "Remove(z): new root")
  END BLOCK

  ! Test 3: an empty z changes nothing
  BLOCK
    TYPE(IntBinaryTree_) :: z

    CALL z%Initiate()
    CALL tree%Remove(z)
    CALL OK(tree%Size() .EQ. 1, "Remove(z): empty z, tree Size")
    CALL OK(z%ASSOCIATED(), "Remove(z): empty z is kept")
    CALL z%DEALLOCATE()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
