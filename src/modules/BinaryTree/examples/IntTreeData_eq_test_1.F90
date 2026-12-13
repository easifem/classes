!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Compare IntTreeData_ values with IntTreeData_eq and _lt
!
! IntBinaryTree_ uses these two functions to order its values.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE IntTreeData_Class, ONLY: IntTreeData_
  USE IntTreeData_Class, ONLY: IntTreeData_eq
  USE IntTreeData_Class, ONLY: IntTreeData_lt
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(IntTreeData_) :: a, b, c

  CALL e%SetQuietMode(math%yes)

  a%VALUE = 3
  b%VALUE = 3
  c%VALUE = 5

  ! Test 1: IntTreeData_eq
  BLOCK
    CALL OK(IntTreeData_eq(a, b), "IntTreeData_eq: equal values")
    CALL OK(.NOT. IntTreeData_eq(a, c), "IntTreeData_eq: different")
  END BLOCK

  ! Test 2: IntTreeData_lt
  BLOCK
    CALL OK(IntTreeData_lt(a, c), "IntTreeData_lt: 3 < 5")
    CALL OK(.NOT. IntTreeData_lt(c, a), "IntTreeData_lt: not 5 < 3")
    CALL OK(.NOT. IntTreeData_lt(a, b), "IntTreeData_lt: not 3 < 3")
  END BLOCK

END PROGRAM main
