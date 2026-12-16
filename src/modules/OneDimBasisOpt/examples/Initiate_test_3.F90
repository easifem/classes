!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate an object again with a lower order

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, quad2
TYPE(ElemShapeData_) :: elemsd, elemsd2
REAL(DFP) :: xij(3, 10)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

! The interpolation points are made by Lagrange_GetLocalElemShapeData.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=3_I4B, &
                  quadratureOrder=6_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

! Test 1: order 3 has 4 interpolation points
BLOCK
  CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(ncol .EQ. 4_I4B, "4 points for order 3")
END BLOCK

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=1_I4B, &
                  quadratureOrder=2_I4B)
CALL obj%GetQuadraturePoints(quad=quad2)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd2, quad=quad2)

! Test 2: the points of order 3 are gone, order 1 has 2 points
BLOCK
  xij = 0.0_DFP
  CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(ncol .EQ. 2_I4B, "2 points for order 1")
  CALL OK(ABS(xij(1, 1) + 1.0_DFP) .LT. tol, "first point is -1")
  CALL OK(ABS(xij(1, 2) - 1.0_DFP) .LT. tol, "second point is 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
