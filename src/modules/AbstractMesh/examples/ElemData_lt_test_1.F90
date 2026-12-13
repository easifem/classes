!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Compare two elements with Elemdata_lt
!
! Elemdata_lt(a, b) is the "less than" operator of Elemdata_. It
! compares the global element numbers of a and b.
!
! Expected to fail: Elemdata_lt returns a > b at present.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_lt
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: obj1, obj2

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=obj1, globalElemNum=13_I4B)
  CALL Elemdata_Set(obj=obj2, globalElemNum=15_I4B)

  ! Test 1: 13 < 15
  BLOCK
    CALL OK(Elemdata_lt(obj1, obj2), "lt: 13 < 15")
  END BLOCK

  ! Test 2: not 15 < 13, and not 13 < 13
  BLOCK
    CALL OK(.NOT. Elemdata_lt(obj2, obj1), "lt: not 15 < 13")
    CALL OK(.NOT. Elemdata_lt(obj1, obj1), "lt: not 13 < 13")
  END BLOCK

END PROGRAM main
