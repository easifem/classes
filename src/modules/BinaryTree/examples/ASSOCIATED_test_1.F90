!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ASSOCIATED tells if the tree has a root node
!
! A tree is associated after Initiate and not after Unlink.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE IntBinaryTree_Class, ONLY: IntBinaryTree_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(IntBinaryTree_) :: tree

  CALL e%SetQuietMode(math%yes)

  ! Test 1: a declared tree is not associated
  BLOCK
    CALL OK(.NOT. tree%ASSOCIATED(), "ASSOCIATED: false before Initiate")
  END BLOCK

  ! Test 2: an initiated tree is associated
  BLOCK
    CALL tree%Initiate()
    CALL OK(tree%ASSOCIATED(), "ASSOCIATED: true after Initiate")
  END BLOCK

  ! Test 3: an unlinked tree is not associated
  BLOCK
    TYPE(IntBinaryTree_) :: handle

    handle = tree%GetNode(0)
    CALL handle%Unlink()
    CALL OK(.NOT. handle%ASSOCIATED(), "ASSOCIATED: false after Unlink")
    CALL OK(tree%ASSOCIATED(), "ASSOCIATED: Unlink keeps the source")
  END BLOCK

  CALL tree%DEALLOCATE()

END PROGRAM main
