!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert(z) puts each value of a multi-value z at its place
!
! The tree holds 5. z holds 3 with the right child 9.
! Insert(z) inserts 3 and 9 one by one, so 9 goes right of 5.
! z keeps its own nodes and is not changed.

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
  TYPE(IntBinaryTree_) :: z
  TYPE(IntTreeData_), TARGET :: vals(3)
  TYPE(IntTreeData_), POINTER :: p
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: keys(3) = [5, 3, 9]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO

  CALL tree%Initiate()
  CALL tree%Insert(vals(1))

  CALL z%Initiate()
  CALL z%Insert(vals(2))
  CALL z%Insert(vals(3))

  CALL tree%Insert(z)

  ! Test 1: every value of z is found in the tree
  BLOCK
    CALL OK(tree%Size() .EQ. 3, "Insert(z): Size with multi-value z")

    p => tree%GetValuePointer(IntTreeData_(9))
    CALL OK(ASSOCIATED(p, vals(3)), "Insert(z): child of z is found")

    p => tree%GetValuePointer(IntTreeData_(3))
    CALL OK(ASSOCIATED(p, vals(2)), "Insert(z): root of z is found")

    p => tree%GetMaxPointer()
    CALL OK(ASSOCIATED(p, vals(3)), "Insert(z): max value")
  END BLOCK

  ! Test 2: z is not changed by Insert or by a later Remove
  BLOCK
    CALL tree%Remove(vals(2))
    CALL OK(z%Size() .EQ. 2, "Insert(z): Size of z kept")

    p => z%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(2)), "Insert(z): z independent of tree")

    p => z%GetMaxPointer()
    CALL OK(ASSOCIATED(p, vals(3)), "Insert(z): max of z kept")
  END BLOCK

  CALL z%DEALLOCATE()
  CALL tree%DEALLOCATE()

END PROGRAM main
