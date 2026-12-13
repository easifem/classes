!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Change the polynomial order of a triangle Lagrange element
!
! SetOrder is implemented by the child class. For a Lagrange triangle of
! order p the cell has (p+1)(p+2)/2 shape functions. The test changes the
! order with the order and the anisoOrder arguments and checks GetParam
! and the size of the local shape data.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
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
TYPE(ElemShapeData_) :: elemsd
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])

! Test 1: order 2 with the order argument
BLOCK
  CALL obj%SetOrder(order=2_I4B)
  CALL obj%GetParam(order=order)
  CALL OK(order .EQ. 2_I4B, "order=2: GetParam")
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  CALL OK(elemsd%nns .EQ. 6_I4B, "order=2: six shape functions")
END BLOCK

! Test 2: order 3 with the anisoOrder argument
BLOCK
  CALL obj%SetOrder(anisoOrder=[3_I4B, 3_I4B])
  CALL obj%GetParam(order=order)
  CALL OK(order .EQ. 3_I4B, "anisoOrder=3: GetParam")
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  CALL OK(elemsd%nns .EQ. 10_I4B, "anisoOrder=3: ten shape functions")
END BLOCK

! Test 3: back to order 1
BLOCK
  CALL obj%SetOrder(order=1_I4B)
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  CALL OK(elemsd%nns .EQ. 3_I4B, "order=1: three shape functions")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
