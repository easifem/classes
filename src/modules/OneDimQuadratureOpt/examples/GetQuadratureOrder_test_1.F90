!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetQuadratureOrder returns the order, or 0 when nips is set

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

! Test 1: default object has order 0
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "default is 0")
END BLOCK

! Test 2: rule sized by order
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=6_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 6_I4B, "order is 6")
END BLOCK

! Test 3: rule sized by nips
BLOCK
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, nips=3_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
