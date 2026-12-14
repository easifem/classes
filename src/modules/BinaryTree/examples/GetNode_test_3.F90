!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Getters of a tree without a sentinel allocate nothing
!
! GetNode, GetMin, GetMax, GetSuccessor and GetPredecessor of a tree
! without a sentinel return a tree without a sentinel. They do not
! allocate a node.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE IntBinaryTree_Class, ONLY: IntBinaryTree_
  USE IntTreeData_Class, ONLY: IntTreeData_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(IntBinaryTree_) :: tree

  CALL e%SetQuietMode(math%yes)

  ! Test 1: GetNode(value) and GetNode(opt)
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetNode(IntTreeData_(3))
    CALL OK(.NOT. sub%ASSOCIATED(), "GetNode(value): no sentinel")
    sub = tree%GetNode(0)
    CALL OK(.NOT. sub%ASSOCIATED(), "GetNode(0): no sentinel")
  END BLOCK

  ! Test 2: GetMin and GetMax
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetMin()
    CALL OK(.NOT. sub%ASSOCIATED(), "GetMin: no sentinel")
    sub = tree%GetMax()
    CALL OK(.NOT. sub%ASSOCIATED(), "GetMax: no sentinel")
  END BLOCK

  ! Test 3: GetSuccessor and GetPredecessor
  BLOCK
    TYPE(IntBinaryTree_) :: sub

    sub = tree%GetSuccessor()
    CALL OK(.NOT. sub%ASSOCIATED(), "GetSuccessor: no sentinel")
    sub = tree%GetPredecessor()
    CALL OK(.NOT. sub%ASSOCIATED(), "GetPredecessor: no sentinel")
    CALL OK(sub%Size() .EQ. 0, "GetPredecessor: Size is 0")
  END BLOCK

END PROGRAM main
