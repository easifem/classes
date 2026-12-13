!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the number of quadrature points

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

! Test 1: Gauss-Legendre of order 6 has 4 points
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, quadratureType=ipopt%GaussLegendre, &
                    quadratureOrder=6_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

! Test 2: Gauss-Legendre of order 1 has 1 point
BLOCK
  CALL obj%SetQuadratureOrder(order=1_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 1_I4B, "1 point")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
