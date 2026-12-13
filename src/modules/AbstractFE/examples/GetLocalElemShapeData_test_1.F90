!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Evaluate reference shape functions of a quadratic triangle
!
! GetLocalElemShapeData is implemented by the child class. It evaluates
! the shape functions and their reference derivatives at the points of
! quad. The shape functions sum to one at every point, so their
! derivatives sum to zero. The weights in elemsd%ws are the weights of
! quad.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(ElemShapeData_) :: elemsd
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: nns, nips
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
nns = elemsd%nns
nips = elemsd%nips

! Test 1: sizes
BLOCK
  CALL OK(nns .EQ. 6_I4B, "quadratic triangle: six shape functions")
  CALL OK(nips .EQ. SIZE(quad%points, 2), "one column per point")
  CALL OK(elemsd%xidim .EQ. 2_I4B, "reference dimension is 2")
END BLOCK

! Test 2: partition of unity
BLOCK
  CALL OK(ALL(ABS(SUM(elemsd%N(1:nns, 1:nips), DIM=1) - 1.0_DFP) &
              .LT. tol), "shape functions sum to one")
END BLOCK

! Test 3: reference derivatives sum to zero
BLOCK
  CALL OK(ALL(ABS(SUM(elemsd%dNdXi(1:nns, 1:2, 1:nips), DIM=1)) &
              .LT. tol), "derivatives sum to zero")
END BLOCK

! Test 4: weights are copied from quad
BLOCK
  CALL OK(ALL(ABS(elemsd%ws(1:nips) - quad%points(3, 1:nips)) .LT. tol), &
          "weights match quad")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
