!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTotalQuadraturePoints for several rules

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

! Test 1: Gauss-Legendre, 1 + order/2 points
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=4_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "GL order 4: 3")
END BLOCK

! Test 2: Gauss-Legendre-Radau, 2 + (order-1)/2 points
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendreRadau, &
                    order=4_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "GLR order 4: 3")
END BLOCK

! Test 3: Gauss-Legendre-Lobatto, 2 + order/2 points
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendreLobatto, &
                    order=4_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "GLL order 4: 4")
END BLOCK

! Test 4: nips is returned as given
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, nips=7_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 7_I4B, "nips 7")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
