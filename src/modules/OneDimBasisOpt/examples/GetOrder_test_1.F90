!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetOrder returns the order of the basis functions

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default order is 0
BLOCK
  CALL OK(obj%GetOrder() .EQ. 0_I4B, "default order is 0")
END BLOCK

! Test 2: order given to Initiate
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=5_I4B, quadratureOrder=10_I4B)
  CALL OK(obj%GetOrder() .EQ. 5_I4B, "order is 5")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
