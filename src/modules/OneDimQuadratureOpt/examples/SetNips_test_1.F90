!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetNips switches the rule to be sized by its number of points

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

CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=9_I4B)

! Test 1: nips replaces the order
BLOCK
  INTEGER(I4B) :: nips
  CALL obj%SetNips(nips=2_I4B)
  CALL obj%GetParam(nips=nips)
  CALL OK(nips .EQ. 2_I4B, "nips is 2")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "2 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
