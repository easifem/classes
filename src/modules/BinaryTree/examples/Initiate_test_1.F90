!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an empty IntBinaryTree_ and initiate one from another
!
! Initiate() allocates the root node of an empty tree.
! Initiate(other) builds a tree with the same values as other.
! The tree stores pointers to the values, so the values must be
! targets that outlive the tree.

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

  ! Test 1: Initiate() gives an empty tree
  BLOCK
    CALL OK(.NOT. tree%ASSOCIATED(), "Initiate: not associated before")
    CALL tree%Initiate()
    CALL OK(tree%ASSOCIATED(), "Initiate: associated after")
    CALL OK(tree%Size() .EQ. 0, "Initiate: Size is 0")
  END BLOCK

  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 2: Initiate(other) gives a tree with the same values
  BLOCK
    TYPE(IntBinaryTree_) :: copy
    TYPE(IntTreeData_), POINTER :: p

    CALL copy%Initiate(tree)
    CALL OK(copy%Size() .EQ. tree%Size(), "Initiate(other): Size")

    p => copy%GetMinPointer()
    CALL OK(p%VALUE .EQ. 1, "Initiate(other): min value")

    p => copy%GetMaxPointer()
    CALL OK(p%VALUE .EQ. 8, "Initiate(other): max value")

    ! A copy does not change when the source changes.
    CALL tree%Remove(vals(4))
    p => copy%GetMinPointer()
    CALL OK(p%VALUE .EQ. 1, "Initiate(other): independent of other")
    CALL OK(copy%Size() .EQ. 5, "Initiate(other): Size after Remove")

    ! The copy owns its nodes, so it frees them.
    CALL copy%DEALLOCATE()
    CALL tree%Insert(vals(4))
  END BLOCK

  ! Test 3: Initiate() on a filled tree gives an empty tree
  BLOCK
    TYPE(IntBinaryTree_) :: other

    CALL other%Initiate()
    CALL other%Insert(vals(1))
    CALL other%Insert(vals(2))
    CALL other%Initiate()
    CALL OK(other%Size() .EQ. 0, "Initiate: re-initiate gives Size 0")
    CALL other%DEALLOCATE()
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
