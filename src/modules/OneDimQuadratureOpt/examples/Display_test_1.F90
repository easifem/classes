!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of OneDimQuadratureOpt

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

CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B)

! Test 1: Display writes the object and returns
BLOCK
  CALL obj%Display(msg="OneDimQuadratureOpt:")
  CALL OK(.TRUE., "Display returns")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
