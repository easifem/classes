!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the order of an element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: order from Initiate
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                    order=5_I4B)
  CALL OK(obj%GetOrder() .EQ. 5_I4B, "order is 5")
END BLOCK

! Test 2: order from SetOrder
BLOCK
  CALL obj%SetOrder(order=2_I4B)
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
