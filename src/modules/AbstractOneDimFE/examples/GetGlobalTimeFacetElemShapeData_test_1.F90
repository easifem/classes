!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shape data at the two end points of the time element [1, 3]

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj
TYPE(ElemShapeData_) :: elemsd, geoelemsd
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=2_I4B)
CALL obj%GetGlobalTimeFacetElemShapeData(elemsd=elemsd, &
       times=[1.0_DFP, 3.0_DFP], geoelemsd=geoelemsd)

! Test 1: two points, three functions
BLOCK
  CALL OK(elemsd%nips .EQ. 2_I4B, "nips is 2")
  CALL OK(elemsd%nns .EQ. 3_I4B, "nns is 3")
END BLOCK

! Test 2: the points are the end times
BLOCK
  CALL OK(ABS(elemsd%coord(1, 1) - 1.0_DFP) .LT. tol, "t1 is 1")
  CALL OK(ABS(elemsd%coord(1, 2) - 3.0_DFP) .LT. tol, "t2 is 3")
END BLOCK

! Test 3: vertex functions at the end times
BLOCK
  CALL OK(ABS(elemsd%N(1, 1) - 1.0_DFP) .LT. tol, "N1 = 1 at t1")
  CALL OK(ABS(elemsd%N(2, 2) - 1.0_DFP) .LT. tol, "N2 = 1 at t2")
  CALL OK(ALL(ABS(elemsd%N(3, 1:2)) .LT. tol), "bubble is 0 at ends")
END BLOCK

! Test 4: the order of the element is kept
BLOCK
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is still 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
