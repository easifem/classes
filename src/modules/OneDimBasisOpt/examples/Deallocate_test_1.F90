!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate resets OneDimBasisOpt to its default values

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="DG", baseInterpolation="Hierarchy", &
                  order=4_I4B, quadratureOrder=6_I4B)

CALL obj%DEALLOCATE()

! Test 1: order and tdof go back to 0
BLOCK
  CALL OK(obj%GetOrder() .EQ. 0_I4B, "order is 0")
  CALL OK(obj%GetTotalDOF() .EQ. 0_I4B, "tdof is 0")
END BLOCK

! Test 2: names go back to H1 and LAGR
BLOCK
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "baseContinuity is H1")
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", &
          "baseInterpolation is LAGR")
END BLOCK

! Test 3: quadrature order goes back to 0
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "quadrature order is 0")
END BLOCK

END PROGRAM main
