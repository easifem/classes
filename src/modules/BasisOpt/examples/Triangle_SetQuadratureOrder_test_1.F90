!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Triangle_SetQuadratureOrder raises the accuracy of the rule

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: orders(3), nrow, ncol, n1, n6
REAL(DFP) :: coord(3, 8), area, ws(256)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[1_I4B])

! Area of the reference triangle from its vertices
CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
area = 0.5_DFP * ABS( &
       (coord(1, 2) - coord(1, 1)) * (coord(2, 3) - coord(2, 1)) - &
       (coord(1, 3) - coord(1, 1)) * (coord(2, 2) - coord(2, 1)))

CALL obj%Triangle_GetQuadraturePoints(quad)
n1 = GetTotalQuadraturePoints(quad)

! Test 1: a higher order stores the order and gives more points
BLOCK
  CALL obj%Triangle_SetQuadratureOrder(order=6_I4B)
  CALL obj%GetParam(quadratureOrder=orders)
  CALL obj%Triangle_GetQuadraturePoints(quad)
  n6 = GetTotalQuadraturePoints(quad)
  CALL OK(orders(1) .EQ. 6_I4B, "order stored")
  CALL OK(n6 .GT. n1, "more points for higher order")
END BLOCK

! Test 2: the weights add up to the area of the reference triangle
BLOCK
  CALL GetQuadratureWeights_(obj=quad, weights=ws, tsize=n6)
  CALL OK(ABS(SUM(ws(1:n6)) - area) .LT. tol, "sum of weights")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
