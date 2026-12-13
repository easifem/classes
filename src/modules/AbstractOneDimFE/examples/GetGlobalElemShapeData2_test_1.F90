!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build quadrature, geometry and global shape data in one call

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=3_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)
xij(1, :) = [1.0_DFP, 4.0_DFP]

! Test 1: the routine builds the quadrature points
BLOCK
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd, geoelemsd
  CALL obj%GetGlobalElemShapeData2(elemsd=elemsd, xij=xij, &
                                   geoelemsd=geoelemsd, quad=quad)
  CALL OK(GetTotalQuadraturePoints(obj=quad) .EQ. 4_I4B, "quad has 4")
  CALL OK(geoelemsd%nns .EQ. 2_I4B, "geometry is linear")
  CALL OK(elemsd%nns .EQ. 4_I4B, "elemsd has 4 functions")
  CALL OK(ABS(SUM(elemsd%ws(1:4) * elemsd%js(1:4)) - 3.0_DFP) .LT. tol, &
          "length is 3")
END BLOCK

! Test 2: the order of the element is kept
BLOCK
  CALL OK(obj%GetOrder() .EQ. 3_I4B, "order is still 3")
END BLOCK

! Test 3: doNotInitQuad uses the quadrature points you pass
BLOCK
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd, geoelemsd
  CALL obj%SetQuadratureOrder(order=10_I4B)
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%SetQuadratureOrder(order=6_I4B)
  CALL obj%GetGlobalElemShapeData2(elemsd=elemsd, xij=xij, &
                    geoelemsd=geoelemsd, quad=quad, doNotInitQuad=.TRUE.)
  CALL OK(elemsd%nips .EQ. 6_I4B, "elemsd uses the 6 given points")
  CALL OK(ABS(SUM(elemsd%ws(1:6) * elemsd%js(1:6)) - 3.0_DFP) .LT. tol, &
          "length is 3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
