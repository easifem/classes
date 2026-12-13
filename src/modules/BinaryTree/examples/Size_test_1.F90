!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Size returns the number of values in an IntBinaryTree_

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

  ! Test 1: a tree that is not initiated has Size 0
  BLOCK
    CALL OK(tree%Size() .EQ. 0, "Size: 0 before Initiate")
  END BLOCK

  ! Test 2: an empty tree has Size 0
  BLOCK
    CALL tree%Initiate()
    CALL OK(tree%Size() .EQ. 0, "Size: 0 after Initiate")
  END BLOCK

  ! Test 3: Size counts the inserted values
  BLOCK
    DO ii = 1, SIZE(vals)
      CALL tree%Insert(vals(ii))
    END DO
    CALL OK(tree%Size() .EQ. 5, "Size: 5 after five inserts")
  END BLOCK

  ! Test 4: Size of a subtree returned by GetNode(value)
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    ! Subtree of 3 holds 1, 3 and 4
    sub = tree%GetNode(IntTreeData_(3))
    CALL OK(sub%Size() .EQ. 3, "Size: subtree of 3")
    CALL sub%Unlink()
  END BLOCK

  ! Test 5: Size after Remove
  BLOCK
    CALL tree%Remove(IntTreeData_(3))
    CALL OK(tree%Size() .EQ. 4, "Size: 4 after one Remove")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
