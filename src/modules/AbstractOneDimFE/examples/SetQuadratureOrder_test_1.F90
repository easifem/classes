!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Change the order of the quadrature rule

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
                  order=2_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=2_I4B)

! Test 1: the quadrature order changes
BLOCK
  CALL obj%SetQuadratureOrder(order=10_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 10_I4B, "quadrature order is 10")
END BLOCK

! Test 2: Gauss-Legendre needs 6 points for order 10
BLOCK
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6_I4B, "6 points")
END BLOCK

! Test 3: the order of the basis does not change
BLOCK
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "basis order is 2")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
