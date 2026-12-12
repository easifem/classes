!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetNode(value) returns the subtree whose root holds value
!
! The returned tree shares its nodes with the source tree. Release
! it with Unlink, never with Deallocate.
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

  ! Test 1: GetNode finds a stored value
  BLOCK
    TYPE(IntBinaryTree_) :: sub
    TYPE(IntTreeData_), POINTER :: p

    sub = tree%GetNode(IntTreeData_(3))
    CALL OK(sub%ASSOCIATED(), "GetNode(value): found")
    p => sub%GetValuePointer()
    CALL OK(p%VALUE .EQ. 3, "GetNode(value): root value")
    CALL OK(sub%Size() .EQ. 3, "GetNode(value): subtree size")
    CALL sub%Unlink()
  END BLOCK

  ! Test 2: GetNode finds a leaf
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetNode(IntTreeData_(8))
    CALL OK(sub%Size() .EQ. 1, "GetNode(value): leaf size")
    CALL sub%Unlink()
  END BLOCK

  ! Test 3: GetNode of a missing value is not associated
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetNode(IntTreeData_(2))
    CALL OK(.NOT. sub%ASSOCIATED(), "GetNode(value): missing value")
    CALL OK(sub%Size() .EQ. 0, "GetNode(value): missing value size")
    CALL sub%Unlink()
  END BLOCK

  ! Test 4: the source tree is unchanged
  BLOCK
    CALL OK(tree%Size() .EQ. 5, "GetNode(value): source unchanged")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
