!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: SetParam with order or nips, the last one set sizes the rule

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

CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, nips=2_I4B)

! Test 1: order replaces nips
BLOCK
  CALL obj%SetParam(order=7_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "order 7: 4 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 7_I4B, "order is 7")
END BLOCK

! Test 2: nips replaces order
BLOCK
  CALL obj%SetParam(nips=3_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "nips 3: 3 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is not in use")
END BLOCK

! Test 3: nips wins when both are present
BLOCK
  INTEGER(I4B) :: order
  CALL obj%SetParam(order=3_I4B, nips=6_I4B)
  CALL obj%GetParam(order=order)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6_I4B, "both: 6 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "both: order not in use")
  CALL OK(order .EQ. 3_I4B, "both: order is stored")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
