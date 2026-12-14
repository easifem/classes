!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert(z) skips a tree z that holds no value
!
! A tree z that is initiated but empty has a sentinel without a
! value. Inserting it into a tree changes nothing.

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
  TYPE(IntTreeData_), TARGET :: vals(2)
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: keys(2) = [5, 3]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO

  CALL tree%Initiate()

  ! Test 1: insert an empty z into an empty tree
  BLOCK
    TYPE(IntBinaryTree_) :: z

    CALL z%Initiate()
    CALL tree%Insert(z)
    CALL OK(tree%Size() .EQ. 0, "Insert(z): empty z into empty tree")
    CALL tree%Insert(vals(1))
    CALL OK(tree%Size() .EQ. 1, &
            "Insert(z): Insert after empty z into empty tree")
    CALL z%DEALLOCATE()
  END BLOCK

  ! Test 2: insert an empty z into a filled tree
  BLOCK
    TYPE(IntBinaryTree_) :: z
    TYPE(IntTreeData_), POINTER :: p

    CALL z%Initiate()
    CALL tree%Insert(z)
    CALL OK(tree%Size() .EQ. 1, "Insert(z): empty z into filled tree")
    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(1)), &
            "Insert(z): value after empty z")
    CALL z%DEALLOCATE()
  END BLOCK

  ! Test 3: the tree still takes values afterwards
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Insert(vals(2))
    CALL OK(tree%Size() .EQ. 2, "Insert(z): Size after empty z")
    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(2)), "Insert(z): min after empty z")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
