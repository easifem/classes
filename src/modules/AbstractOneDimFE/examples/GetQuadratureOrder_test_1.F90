!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the order of the quadrature rule

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)

! Test 1: order from Initiate
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 4_I4B, "quadrature order is 4")
END BLOCK

! Test 2: order from SetQuadratureOrder
BLOCK
  CALL obj%SetQuadratureOrder(order=7_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 7_I4B, "quadrature order is 7")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
