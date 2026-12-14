!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Quadrangle_SetQuadratureOrder with one or two orders

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: orders(3)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureType=[qp%GaussLegendre], &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[1_I4B])

! Test 1: one order is used in both directions: 3 x 3 points
BLOCK
  CALL obj%Quadrangle_SetQuadratureOrder(order=[5_I4B])
  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  CALL OK(GetTotalQuadraturePoints(quad) .EQ. 9_I4B, "same order: 9")
END BLOCK

! Test 2: two orders give 2 x 3 points
BLOCK
  CALL obj%Quadrangle_SetQuadratureOrder(order=[3_I4B, 5_I4B])
  CALL obj%GetParam(quadratureOrder=orders)
  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  CALL OK(ALL(orders(1:2) .EQ. [3_I4B, 5_I4B]), "orders stored")
  CALL OK(GetTotalQuadraturePoints(quad) .EQ. 6_I4B, "mixed order: 6")
END BLOCK

! Test 3: order1 and order2 give the same result
BLOCK
  CALL obj%Quadrangle_SetQuadratureOrder(order1=5_I4B, order2=3_I4B)
  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  CALL OK(GetTotalQuadraturePoints(quad) .EQ. 6_I4B, "order1, order2: 6")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
