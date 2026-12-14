!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Deallocate frees the nodes and leaves no sentinel
!
! After Deallocate the tree has no sentinel node. Call Initiate before
! you insert values again. The values themselves are kept.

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

  ! Test 1: the sentinel is gone after Deallocate
  BLOCK
    CALL tree%DEALLOCATE()
    CALL OK(.NOT. tree%ASSOCIATED(), "Deallocate: no sentinel")
    CALL OK(tree%Size() .EQ. 0, "Deallocate: Size is 0")
    CALL OK(vals(3)%VALUE .EQ. 8, "Deallocate: values are kept")
  END BLOCK

  ! Test 2: a second Deallocate does nothing
  BLOCK
    CALL tree%DEALLOCATE()
    CALL OK(.NOT. tree%ASSOCIATED(), "Deallocate: twice")
  END BLOCK

  ! Test 3: Insert without Initiate does nothing
  BLOCK
    CALL tree%Insert(vals(1))
    CALL OK(tree%Size() .EQ. 0, "Deallocate: Insert needs Initiate")
  END BLOCK

  ! Test 4: Initiate makes the tree usable again
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Initiate()
    DO ii = 1, SIZE(vals)
      CALL tree%Insert(vals(ii))
    END DO
    CALL OK(tree%Size() .EQ. 3, "Deallocate: refill after Initiate")
    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(2)), "Deallocate: min after refill")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
