!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Map local shape data to the line element [1, 4]
!
! The test builds the local shape data of an order 1 element. It uses
! the same data for the geometry (isoparametric mapping).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd, geoelemsd
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(1, 2)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=1_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%GetLocalElemShapeData(elemsd=geoelemsd, quad=quad)
CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)

xij(1, :) = [1.0_DFP, 4.0_DFP]
CALL obj%GetGlobalElemShapeData(elemsd=elemsd, xij=xij, &
                                geoelemsd=geoelemsd)

! Test 1: the Jacobian is half the length of the element
BLOCK
  INTEGER(I4B) :: nips
  nips = elemsd%nips
  CALL OK(ALL(ABS(elemsd%js(1:nips) - 1.5_DFP) .LT. tol), "js is 1.5")
END BLOCK

! Test 2: the length of the element
BLOCK
  INTEGER(I4B) :: nips
  nips = elemsd%nips
  CALL OK(ABS(SUM(elemsd%ws(1:nips) * elemsd%js(1:nips)) - 3.0_DFP) &
          .LT. tol, "length is 3")
END BLOCK

! Test 3: the physical points lie inside [1, 4]
BLOCK
  INTEGER(I4B) :: nips
  nips = elemsd%nips
  CALL OK(ALL(elemsd%coord(1, 1:nips) .GT. 1.0_DFP .AND. &
              elemsd%coord(1, 1:nips) .LT. 4.0_DFP), "points in (1, 4)")
END BLOCK

! Test 4: the physical gradients are dN/dx = -1/3 and 1/3
BLOCK
  INTEGER(I4B) :: nips
  nips = elemsd%nips
  CALL OK(ALL(ABS(elemsd%dNdXt(1, 1, 1:nips) + 1.0_DFP / 3.0_DFP) &
              .LT. tol), "dN1/dx = -1/3")
  CALL OK(ALL(ABS(elemsd%dNdXt(2, 1, 1:nips) - 1.0_DFP / 3.0_DFP) &
              .LT. tol), "dN2/dx = 1/3")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
