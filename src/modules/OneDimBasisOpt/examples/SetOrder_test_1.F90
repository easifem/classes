!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetOrder changes the order and the total DOF

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureOrder=2_I4B)

! Test 1: order and tdof are updated together
BLOCK
  CALL obj%SetOrder(order=4_I4B)
  CALL OK(obj%GetOrder() .EQ. 4_I4B, "order is 4")
  CALL OK(obj%GetTotalDOF() .EQ. 5_I4B, "tdof is 5")
END BLOCK

! Test 2: firstCall is set to true
BLOCK
  LOGICAL(LGT) :: firstCall
  CALL obj%SetParam(firstCall=math%no)
  CALL obj%SetOrder(order=2_I4B)
  CALL obj%GetParam(firstCall=firstCall)
  CALL OK(firstCall, "firstCall is true")
END BLOCK

! Test 3: order 0 gives one DOF
BLOCK
  CALL obj%SetOrder(order=0_I4B)
  CALL OK(obj%GetTotalDOF() .EQ. 1_I4B, "tdof is 1 for order 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
