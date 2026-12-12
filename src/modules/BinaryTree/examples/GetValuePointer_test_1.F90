!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetValuePointer(value) returns a pointer to a stored value
!
! The pointer points to the value that was inserted, not to a copy.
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

  ! Test 1: an empty tree gives a null pointer
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    CALL tree%Initiate()
    p => tree%GetValuePointer(IntTreeData_(5))
    CALL OK(.NOT. ASSOCIATED(p), "GetValuePointer(value): empty tree")
  END BLOCK

  DO ii = 1, SIZE(vals)
    CALL tree%Insert(vals(ii))
  END DO

  ! Test 2: each stored value is found
  BLOCK
    TYPE(IntTreeData_), POINTER :: p
    LOGICAL :: isok

    isok = .TRUE.
    DO ii = 1, SIZE(vals)
      p => tree%GetValuePointer(IntTreeData_(keys(ii)))
      isok = isok .AND. ASSOCIATED(p, vals(ii))
    END DO
    CALL OK(isok, "GetValuePointer(value): points to inserted value")
  END BLOCK

  ! Test 3: a missing value gives a null pointer
  ! Known bug: a missing value returns the last value visited.
  BLOCK
    TYPE(IntTreeData_), POINTER :: p

    p => tree%GetValuePointer(IntTreeData_(2))
    CALL OK(.NOT. ASSOCIATED(p), "GetValuePointer(value): missing 2")
    p => tree%GetValuePointer(IntTreeData_(100))
    CALL OK(.NOT. ASSOCIATED(p), "GetValuePointer(value): missing 100")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
