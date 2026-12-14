!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the configured cell quadrature points
!
! GetTotalQuadraturePoints returns the number of cell quadrature points
! of the stored quadrature options. It equals the number of columns that
! GetQuadraturePoints writes. A higher quadrature order gives more
! points.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: nips4, nips8

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! Test 1: count matches the quadrature points of order 4
BLOCK
  nips4 = obj%GetTotalQuadraturePoints()
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL OK(nips4 .GT. 0_I4B, "order 4: positive count")
  CALL OK(SIZE(quad%points, 2) .EQ. nips4, "order 4: same as quad")
END BLOCK

! Test 2: a higher quadrature order gives more points
BLOCK
  CALL obj%SetQuadratureOrder(order1=8_I4B)
  nips8 = obj%GetTotalQuadraturePoints()
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL OK(SIZE(quad%points, 2) .EQ. nips8, "order 8: same as quad")
  CALL OK(nips8 .GT. nips4, "order 8: more points than order 4")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
