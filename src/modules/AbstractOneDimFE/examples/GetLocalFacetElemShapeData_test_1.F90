!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shape data at the two end points of the reference line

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
TYPE(ElemShapeData_) :: elemsd
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=2_I4B)
CALL obj%GetLocalFacetElemShapeData(elemsd=elemsd)

! Test 1: one point per end point, one function per DOF
BLOCK
  CALL OK(elemsd%nips .EQ. 2_I4B, "nips is 2")
  CALL OK(elemsd%nns .EQ. 3_I4B, "nns is 3")
END BLOCK

! Test 2: vertex functions are 1 at their own end point
BLOCK
  CALL OK(ABS(elemsd%N(1, 1) - 1.0_DFP) .LT. tol, "N1 = 1 at x = -1")
  CALL OK(ABS(elemsd%N(2, 1)) .LT. tol, "N2 = 0 at x = -1")
  CALL OK(ABS(elemsd%N(1, 2)) .LT. tol, "N1 = 0 at x = 1")
  CALL OK(ABS(elemsd%N(2, 2) - 1.0_DFP) .LT. tol, "N2 = 1 at x = 1")
END BLOCK

! Test 3: the bubble function is 0 at both end points
BLOCK
  CALL OK(ALL(ABS(elemsd%N(3, 1:2)) .LT. tol), "bubble is 0 at ends")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
