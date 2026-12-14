!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Change the order of an initiated element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=1_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)

! Test 1: the order changes
BLOCK
  CALL obj%SetOrder(order=3_I4B)
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is 3")
END BLOCK

! Test 2: the quadrature rule does not change
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 6_I4B, "quadrature order is 6")
END BLOCK

! Test 3: the shape data has order + 1 functions
BLOCK
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  CALL OK(elemsd%nns .EQ. 4_I4B, "nns is 4")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
