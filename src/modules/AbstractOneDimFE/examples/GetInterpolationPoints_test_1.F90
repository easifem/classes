!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the interpolation points of a Lagrange element
!
! The element stores its interpolation points when it builds the shape
! data. So the test calls GetLocalElemShapeData first.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, ipType=ipopt%Equidistance, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)

! Test 1: size of the result
BLOCK
  REAL(DFP) :: xij(3, 10)
  INTEGER(I4B) :: nrow, ncol
  xij = 0.0_DFP
  CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1_I4B, "nrow is 1")
  CALL OK(ncol .EQ. 3_I4B, "ncol is 3")
END BLOCK

! Test 2: vertices first, then the internal point
BLOCK
  REAL(DFP) :: xij(3, 10)
  INTEGER(I4B) :: nrow, ncol
  xij = 0.0_DFP
  CALL obj%GetInterpolationPoints(xij=xij, nrow=nrow, ncol=ncol)
  CALL OK(ABS(xij(1, 1) + 1.0_DFP) .LT. tol, "point 1 is -1")
  CALL OK(ABS(xij(1, 2) - 1.0_DFP) .LT. tol, "point 2 is 1")
  CALL OK(ABS(xij(1, 3)) .LT. tol, "point 3 is 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
