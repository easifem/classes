!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate empties an IntBinaryTree_
!
! Deallocate removes all nodes. The stored values are not
! deallocated. Call it only on the tree that owns the nodes, never
! on a subtree from GetNode, GetMin or GetMax.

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

  ! Test 1: Deallocate a tree that is not initiated
  BLOCK
    CALL tree%DEALLOCATE()
    CALL OK(tree%Size() .EQ. 0, "Deallocate: tree not initiated")
  END BLOCK

  CALL tree%Initiate()
  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 2: Deallocate a filled tree
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%DEALLOCATE()
    CALL OK(tree%Size() .EQ. 0, "Deallocate: Size is 0")
    p => tree%GetMinPointer()
    CALL OK(.NOT. ASSOCIATED(p), "Deallocate: no values left")
    CALL OK(vals(2)%VALUE .EQ. 3, "Deallocate: values are kept")
  END BLOCK

  ! Test 3: the tree can be filled again
  BLOCK
    CALL tree%Initiate()
    DO ii = 1, SIZE(vals)
      CALL tree%Insert(vals(ii))
    END DO
    CALL OK(tree%Size() .EQ. 3, "Deallocate: refill after Initiate")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
