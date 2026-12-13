!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Insert values into an IntBinaryTree_ and check Size
!
! Insert(value) stores a pointer to value, so value must be a target
! that outlives the tree. A value equal to a stored one is not
! inserted again.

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
  TYPE(IntTreeData_), TARGET :: dup
  INTEGER(I4B) :: ii
  INTEGER(I4B), PARAMETER :: keys(5) = [5, 3, 8, 1, 4]

  CALL e%SetQuietMode(math%yes)

  DO ii = 1, SIZE(keys)
    CALL Initiate(vals(ii), keys(ii))
  END DO
  CALL Initiate(dup, 3)

  CALL tree%Initiate()

  ! Test 1: Size grows by one per new value
  BLOCK
    LOGICAL :: isok

    isok = .TRUE.
    DO ii = 1, SIZE(vals)
      CALL tree%Insert(vals(ii))
      isok = isok .AND. (tree%Size() .EQ. ii)
    END DO
    CALL OK(isok, "Insert: Size after each insert")
  END BLOCK

  ! Test 2: a duplicate value is not inserted
  BLOCK
    CALL tree%Insert(dup)
    CALL OK(tree%Size() .EQ. 5, "Insert: duplicate is ignored")
  END BLOCK

  ! Test 3: the values come out sorted
  BLOCK
    INTEGER(I4B) :: got(10), n

    CALL InOrder(tree, got, n)
    CALL OK(n .EQ. 5, "Insert: in-order count")
    CALL OK(ALL(got(1:n) .EQ. [1, 3, 4, 5, 8]), "Insert: in-order values")
  END BLOCK

  ! Test 4: Insert on a tree that is not initiated does nothing
  BLOCK
    TYPE(IntBinaryTree_) :: other

    CALL other%Insert(vals(1))
    CALL OK(other%Size() .EQ. 0, "Insert: no-op without Initiate")
  END BLOCK

  CALL tree%DEALLOCATE()

CONTAINS

  ! Collect the values in increasing order with GetMin and GetSuccessor
  SUBROUTINE InOrder(obj, ans, n)
    TYPE(IntBinaryTree_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(OUT) :: ans(:)
    INTEGER(I4B), INTENT(OUT) :: n

    TYPE(IntBinaryTree_) :: node
    TYPE(IntTreeData_), POINTER :: p

    n = 0
    node = obj%GetMin()
    walk: DO
      IF (.NOT. node%ASSOCIATED()) EXIT walk
      p => node%GetValuePointer()
      IF (.NOT. ASSOCIATED(p)) EXIT walk
      IF (n .GE. SIZE(ans)) EXIT walk
      n = n + 1
      ans(n) = p%VALUE
      node = node%GetSuccessor()
    END DO walk
    CALL node%Unlink()
  END SUBROUTINE InOrder

END PROGRAM main
