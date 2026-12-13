!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Remove(z) removes the node held by a subtree z
!
! Get z from GetNode, GetMin or GetMax of the same tree. After
! Remove, release z with Unlink.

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

  ! Test 1: remove the minimum node
  BLOCK
    TYPE(IntBinaryTree_) :: z
    TYPE(IntTreeData_), POINTER :: p

    z = tree%GetMin()
    CALL tree%Remove(z)
    CALL z%Unlink()
    CALL OK(tree%Size() .EQ. 2, "Remove(z): min, Size")
    p => tree%GetMinPointer()
    CALL OK(p%VALUE .EQ. 5, "Remove(z): min, new min")
  END BLOCK

  ! Test 2: remove the root
  BLOCK
    TYPE(IntBinaryTree_) :: z
    TYPE(IntTreeData_), POINTER :: p

    z = tree%GetNode(0)
    CALL tree%Remove(z)
    CALL z%Unlink()
    CALL OK(tree%Size() .EQ. 1, "Remove(z): root, Size")
    p => tree%GetValuePointer()
    CALL OK(p%VALUE .EQ. 8, "Remove(z): root, new root")
  END BLOCK

  ! Test 3: a z that is not associated changes nothing
  BLOCK
    TYPE(IntBinaryTree_) :: z

    CALL tree%Remove(z)
    CALL OK(tree%Size() .EQ. 1, "Remove(z): z not associated")
  END BLOCK

  ! Test 4: remove the last value, then insert again
  ! Known bug: removing the last value nullifies the root, so the
  ! next Insert does nothing.
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Remove(vals(3))
    CALL OK(tree%Size() .EQ. 0, "Remove(z): last value, Size")
    CALL tree%Insert(vals(2))
    CALL OK(tree%Size() .EQ. 1, "Remove(z): Insert after last Remove")
    p => tree%GetMinPointer()
    CALL OK(ASSOCIATED(p, vals(2)), &
            "Remove(z): value after last Remove")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
