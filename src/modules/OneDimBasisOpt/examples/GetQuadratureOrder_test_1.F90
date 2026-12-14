!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetQuadratureOrder returns the order, or 0 when nips is set

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: quadrature set by order
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B, quadratureOrder=7_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 7_I4B, "order is 7")
END BLOCK

! Test 2: quadrature set by number of points
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B, quadratureNips=4_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
