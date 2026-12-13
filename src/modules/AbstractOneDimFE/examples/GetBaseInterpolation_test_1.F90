!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the four-letter interpolation code of an element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj1
TYPE(OneDimHierarchicalFE_) :: obj2

CALL e%SetQuietMode(math%yes)

! Test 1: Lagrange
BLOCK
  CALL obj1%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=1_I4B)
  CALL OK(obj1%GetBaseInterpolation() .EQ. "LAGR", "Lagrange gives LAGR")
END BLOCK

! Test 2: Hierarchy
BLOCK
  CALL obj2%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                     order=1_I4B)
  CALL OK(obj2%GetBaseInterpolation() .EQ. "HIER", "Hierarchy gives HIER")
END BLOCK

CALL obj1%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
