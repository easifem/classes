!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetInterpolationPoints after Lagrange_GetLocalElemShapeData

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd
REAL(DFP) :: xij(3, 10)
INTEGER(I4B) :: nrow, ncol
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! The interpolation points are made by Lagrange_GetLocalElemShapeData.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=ipopt%Equidistance, order=2_I4B, &
                  quadratureOrder=4_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

xij = 0.0_DFP
CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)

! Test 1: one column per DOF
BLOCK
  CALL OK(ncol .EQ. 3_I4B, "ncol is tdof")
END BLOCK

! Test 2: VEFC order: vertices -1, 1 then the middle point 0
BLOCK
  CALL OK(ABS(xij(1, 1) + 1.0_DFP) .LT. tol, "first point is -1")
  CALL OK(ABS(xij(1, 2) - 1.0_DFP) .LT. tol, "second point is 1")
  CALL OK(ABS(xij(1, 3)) .LT. tol, "third point is 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
