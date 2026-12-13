!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetOrder switches the rule to be sized by its order

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, nips=5_I4B)

! Test 1: order replaces nips
BLOCK
  CALL obj%SetOrder(order=3_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 3_I4B, "order is 3")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "2 points")
END BLOCK

! Test 2: order 0 gives one Gauss-Legendre point
BLOCK
  CALL obj%SetOrder(order=0_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 1_I4B, "1 point")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
