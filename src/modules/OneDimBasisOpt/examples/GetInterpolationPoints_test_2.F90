!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: GetInterpolationPoints returns the number of points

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
REAL(DFP), PARAMETER :: unused = 100.0_DFP

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd, elemsd2
REAL(DFP) :: xij(3, 10)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=4_I4B, &
                  quadratureOrder=8_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

! Test 1: order 4 has one row and 5 points
BLOCK
  xij = unused
  CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1_I4B, "nrow is 1 for order 4")
  CALL OK(ncol .EQ. 5_I4B, "ncol is 5 for order 4")
END BLOCK

! The work array of the object keeps the size of order 4.
CALL obj%SetOrder(order=1_I4B)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd2, quad=quad)

! Test 2: order 1 has one row and 2 points
BLOCK
  xij = unused
  CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1_I4B, "nrow is 1 for order 1")
  CALL OK(ncol .EQ. 2_I4B, "ncol is 2 for order 1")
  CALL OK(ABS(xij(1, 1) + 1.0_DFP) .LT. tol, "first point is -1")
  CALL OK(ABS(xij(1, 2) - 1.0_DFP) .LT. tol, "second point is 1")
END BLOCK

! Test 3: the rest of xij is not changed
BLOCK
  CALL OK(ALL(ABS(xij(2:3, :) - unused) .LT. tol), &
          "rows 2 and 3 are not changed")
  CALL OK(ALL(ABS(xij(1, 3:) - unused) .LT. tol), &
          "columns after ncol are not changed")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
