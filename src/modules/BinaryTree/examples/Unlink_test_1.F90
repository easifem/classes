!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Unlink releases a subtree without touching the source tree
!
! GetNode, GetMin, GetMax, GetSuccessor and GetPredecessor return
! trees that share nodes with the source. Unlink nullifies the root
! of such a tree and sets its size to zero.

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

  ! Test 1: Unlink empties the subtree
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetNode(IntTreeData_(3))
    CALL sub%Unlink()
    CALL OK(.NOT. sub%ASSOCIATED(), "Unlink: subtree not associated")
    CALL OK(sub%Size() .EQ. 0, "Unlink: subtree Size is 0")
  END BLOCK

  ! Test 2: Unlink keeps the source tree
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    CALL OK(tree%Size() .EQ. 3, "Unlink: source Size kept")
    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(2)), "Unlink: source values kept")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
