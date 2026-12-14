!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Line_SetQuadratureOrder changes the number of Gauss points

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

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureType=[qp%GaussLegendre], &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[1_I4B])

! Test 1: accuracy 1 needs one Gauss-Legendre point
BLOCK
  CALL obj%Line_GetQuadraturePoints(quad)
  CALL OK(GetTotalQuadraturePoints(quad) .EQ. 1_I4B, "order 1: one point")
END BLOCK

! Test 2: accuracy 5 needs three Gauss-Legendre points
BLOCK
  CALL obj%Line_SetQuadratureOrder(order=5_I4B)
  CALL obj%GetParam(quadratureOrder=orders)
  CALL obj%Line_GetQuadraturePoints(quad)
  CALL OK(orders(1) .EQ. 5_I4B, "order stored")
  CALL OK(GetTotalQuadraturePoints(quad) .EQ. 3_I4B, &
          "order 5: three points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
